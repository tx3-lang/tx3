use std::collections::{BTreeMap, HashMap};
use std::path::Path;

use serde::{Deserialize, Serialize};
use serde_json::Value;
use tx3_tir::compile::{CompiledTx, Compiler};
use tx3_tir::encoding::AnyTir;
use tx3_tir::model::core::{Utxo, UtxoRef, UtxoSet};
use tx3_tir::model::v1beta0 as tir;
use tx3_tir::reduce::{Apply as _, ArgMap};
use tx3_tir::Node as _;

use crate::inputs::CanonicalQuery;
use crate::{Error, InputNotResolvedError, UtxoStore};

/// The Cardano ledger's `collateralPercentage` protocol parameter, unchanged on
/// every network since Alonzo. Callers that read live protocol parameters
/// should override it through [`ResolveOptions`].
pub const DEFAULT_COLLATERAL_PERCENTAGE: u64 = 150;

/// Knobs for a resolution run.
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResolveOptions {
    /// How many extra passes the fee/input fixpoint loop may take before
    /// giving up on convergence. Floored at 3.
    pub max_optimize_rounds: usize,

    /// Percentage of the fee that the collateral inputs must cover.
    pub collateral_percentage: u64,
}

impl Default for ResolveOptions {
    fn default() -> Self {
        Self {
            max_optimize_rounds: 3,
            collateral_percentage: DEFAULT_COLLATERAL_PERCENTAGE,
        }
    }
}

impl ResolveOptions {
    pub fn with_max_optimize_rounds(max_optimize_rounds: usize) -> Self {
        Self {
            max_optimize_rounds,
            ..Default::default()
        }
    }
}

fn default_collateral_percentage() -> u64 {
    DEFAULT_COLLATERAL_PERCENTAGE
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub enum ResolveLog {
    ArgsApplied(AnyTir),
    FeesApplied(AnyTir),
    CompilerApplied(AnyTir),
    Reduced(AnyTir),
    InputsResolved(AnyTir),
    FinalReduced(AnyTir),
    Compiled(CompiledTx),
    Converged,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResolveLogEntry {
    pub round: usize,
    pub event: ResolveLog,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct ResolveJob {
    // Inputs (set once at creation)
    pub original_tir: AnyTir,
    pub args: ArgMap,
    pub compiler: Value,

    // Pipeline state
    pub round: usize,
    pub last_eval: Option<CompiledTx>,
    pub converged: bool,

    /// Fee the current pass is resolving against — 0 on the first pass, the
    /// previous pass's fee afterwards. Collateral sizing reads it.
    #[serde(default)]
    pub fees: u64,

    /// `collateralPercentage`, as supplied by the caller's protocol params.
    #[serde(default = "default_collateral_percentage")]
    pub collateral_percentage: u64,

    // Timeline of state changes across all rounds
    pub log: Vec<ResolveLogEntry>,

    // Input resolution state (overwritten each eval pass)
    pub input_queries: Vec<QueryResolution>,
    pub input_pool: Option<HashMap<UtxoRef, Utxo>>,
}

/// Tracks a single input query as it progresses through the resolution
/// pipeline: narrow → approximate (candidates) → assign (selection).
#[derive(Debug, Clone, Serialize, Deserialize)]
pub struct QueryResolution {
    pub name: String,
    pub query: CanonicalQuery,
    /// Ranked candidate UTxOs, set by the approximate stage.
    #[serde(skip)]
    pub candidates: Vec<Utxo>,
    /// Final UTxO selection, set by the assign stage.
    pub selection: Option<UtxoSet>,
}

impl QueryResolution {
    pub fn ensure_resolved(&self, pool_refs: &[UtxoRef]) -> Result<(), Error> {
        match &self.selection {
            Some(sel) if !sel.is_empty() => Ok(()),
            _ => Err(Error::InputNotResolved(Box::new(InputNotResolvedError {
                name: self.name.clone(),
                query: self.query.clone(),
                pool: pool_refs.to_vec(),
            }))),
        }
    }
}

impl ResolveJob {
    pub fn new(tx: AnyTir, args: ArgMap) -> Self {
        Self {
            original_tir: tx,
            args,
            compiler: Value::Null,
            round: 0,
            last_eval: None,
            converged: false,
            fees: 0,
            collateral_percentage: DEFAULT_COLLATERAL_PERCENTAGE,
            log: Vec::new(),
            input_queries: Vec::new(),
            input_pool: None,
        }
    }

    pub fn record(&mut self, event: ResolveLog) {
        self.log.push(ResolveLogEntry {
            round: self.round,
            event,
        });
    }

    pub fn resolved_tir(&self) -> &AnyTir {
        self.log
            .iter()
            .rev()
            .find_map(|entry| match &entry.event {
                ResolveLog::ArgsApplied(tir) => Some(tir),
                _ => None,
            })
            .expect("apply_args must be called before eval_pass")
    }

    /// The TIR handed to the compiler on the latest pass.
    fn latest_compiled_tir(&self) -> Option<&AnyTir> {
        self.log.iter().rev().find_map(|entry| match &entry.event {
            ResolveLog::FinalReduced(tir) => Some(tir),
            _ => None,
        })
    }

    pub fn set_input_queries(&mut self, queries: Vec<(String, CanonicalQuery)>) {
        self.input_queries = queries
            .into_iter()
            .map(|(name, query)| QueryResolution {
                name,
                query,
                candidates: Vec::new(),
                selection: None,
            })
            .collect();
    }

    pub fn pool_refs(&self) -> Vec<UtxoRef> {
        self.input_pool
            .as_ref()
            .map(|p| p.keys().cloned().collect())
            .unwrap_or_default()
    }

    pub fn to_input_map(&self) -> BTreeMap<String, UtxoSet> {
        self.input_queries
            .iter()
            .filter_map(|qr| {
                qr.selection
                    .as_ref()
                    .map(|sel| (qr.name.clone(), sel.clone()))
            })
            .collect()
    }

    fn apply_args(&mut self) -> Result<(), Error> {
        let params = tx3_tir::reduce::find_params(&self.original_tir);

        for (key, ty) in params.iter() {
            if !self.args.contains_key(key) {
                return Err(Error::MissingTxArg {
                    key: key.to_string(),
                    ty: ty.clone(),
                });
            };
        }

        let tir = tx3_tir::reduce::apply_args(self.original_tir.clone(), &self.args)?;
        self.record(ResolveLog::ArgsApplied(tir));

        Ok(())
    }

    async fn eval_pass<C, S>(&mut self, compiler: &mut C, utxos: &S) -> Result<(), Error>
    where
        C: Compiler<Expression = tir::Expression, CompilerOp = tir::CompilerOp>,
        S: UtxoStore,
    {
        let base_tir = self.resolved_tir().clone();
        let fees = self.last_eval.as_ref().map(|e| e.fee).unwrap_or(0);
        self.fees = fees;

        let attempt = tx3_tir::reduce::apply_fees(base_tir, fees)?;
        self.record(ResolveLog::FeesApplied(attempt.clone()));

        let attempt = attempt.apply(compiler)?;
        self.record(ResolveLog::CompilerApplied(attempt.clone()));

        let attempt = tx3_tir::reduce::reduce(attempt)?;
        self.record(ResolveLog::Reduced(attempt.clone()));

        let attempt = self.resolve_inputs(attempt, utxos).await?;
        self.record(ResolveLog::InputsResolved(attempt.clone()));

        let attempt = tx3_tir::reduce::reduce(attempt)?;
        self.record(ResolveLog::FinalReduced(attempt.clone()));

        if !attempt.is_constant() {
            return Err(Error::CantCompileNonConstantTir);
        }

        let eval = compiler.compile(&attempt)?;

        let converged = self.last_eval.as_ref().is_some_and(|prev| eval == *prev);

        self.record(ResolveLog::Compiled(eval.clone()));
        self.last_eval = Some(eval);

        if converged {
            self.converged = true;
            self.record(ResolveLog::Converged);
        }

        self.round += 1;

        Ok(())
    }

    pub async fn execute<C, S>(
        &mut self,
        compiler: &mut C,
        utxos: &S,
        options: &ResolveOptions,
    ) -> Result<CompiledTx, Error>
    where
        C: Compiler<Expression = tir::Expression, CompilerOp = tir::CompilerOp>,
        S: UtxoStore,
    {
        let max_optimize_rounds = options.max_optimize_rounds.max(3);
        self.collateral_percentage = options.collateral_percentage;

        self.compiler = match serde_json::to_value(&*compiler) {
            Ok(value) => value,
            Err(err) => {
                tracing::warn!(error = %err, "failed to serialize compiler for diagnostic dump");
                Value::Null
            }
        };

        self.apply_args()?;

        loop {
            self.eval_pass(compiler, utxos).await?;

            if self.converged || self.round > max_optimize_rounds {
                break;
            }
        }

        if !self.converged {
            // Compilers validate a tx once they see it twice in a row, which is
            // what convergence does. Out of rounds, repeat the last pass.
            if let Some(tir) = self.latest_compiled_tir() {
                compiler.compile(tir)?;
            }
        }

        Ok(self.last_eval.clone().unwrap())
    }
}

pub async fn resolve_tx<C, S>(
    tx: AnyTir,
    args: &ArgMap,
    compiler: &mut C,
    utxos: &S,
    max_optimize_rounds: usize,
) -> Result<CompiledTx, Error>
where
    C: Compiler<Expression = tir::Expression, CompilerOp = tir::CompilerOp>,
    S: UtxoStore,
{
    let options = ResolveOptions::with_max_optimize_rounds(max_optimize_rounds);
    resolve_tx_with_options(tx, args, compiler, utxos, &options).await
}

pub async fn resolve_tx_with_options<C, S>(
    tx: AnyTir,
    args: &ArgMap,
    compiler: &mut C,
    utxos: &S,
    options: &ResolveOptions,
) -> Result<CompiledTx, Error>
where
    C: Compiler<Expression = tir::Expression, CompilerOp = tir::CompilerOp>,
    S: UtxoStore,
{
    let mut job = ResolveJob::new(tx, args.clone());

    let result = job.execute(compiler, utxos, options).await;

    if let Ok(dir) = std::env::var("TX3_DIAGNOSTIC_DUMP") {
        let _ = crate::dump::dump_to_dir(&job, Path::new(&dir));
    }

    result
}

#[cfg(test)]
mod tests {
    use tx3_tir::compile::Error as CompileError;

    use super::*;
    use crate::test_utils as mock;

    /// Never converges, since each pass costs one more than the last, and
    /// rejects a tx it is handed twice in a row.
    #[derive(Default, Serialize, Deserialize)]
    struct RestlessCompiler {
        fee: u64,
        previous: Option<Vec<u8>>,
    }

    impl Compiler for RestlessCompiler {
        type Expression = tir::Expression;
        type CompilerOp = tir::CompilerOp;

        fn compile(&mut self, tir: &AnyTir) -> Result<CompiledTx, CompileError> {
            let AnyTir::V1Beta0(tx) = tir;
            let payload = format!("{:?}", tx.fees).into_bytes();

            if self.previous.as_ref() == Some(&payload) {
                return Err(CompileError::ConsistencyError("judged".to_string()));
            }

            self.fee += 1;
            self.previous = Some(payload.clone());

            Ok(CompiledTx {
                payload,
                hash: vec![],
                fee: self.fee,
                ex_units: 0,
            })
        }

        fn reduce_op(
            &self,
            _: Self::CompilerOp,
        ) -> Result<Self::Expression, tx3_tir::reduce::Error> {
            unreachable!("the tx has no compiler ops")
        }
    }

    #[pollster::test]
    async fn test_unconverged_tx_is_still_validated() {
        let tx = AnyTir::V1Beta0(tir::Tx {
            fees: tir::Expression::EvalParam(Box::new(tir::Param::ExpectFees)),
            references: vec![],
            inputs: vec![],
            outputs: vec![],
            validity: None,
            mints: vec![],
            burns: vec![],
            adhoc: vec![],
            collateral: vec![],
            signers: None,
            metadata: vec![],
        });

        let store = mock::seed_random_memory_store(
            |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, _: u64| {
                mock::utxo_with_random_amount(x, 1..2)
            },
            1..2,
        );

        let mut compiler = RestlessCompiler::default();
        let result = resolve_tx(tx, &ArgMap::new(), &mut compiler, &store, 3).await;

        assert!(
            matches!(&result, Err(Error::CompileError(CompileError::ConsistencyError(x))) if x == "judged"),
            "expected the compiler's verdict, got {result:?}"
        );
    }
}
