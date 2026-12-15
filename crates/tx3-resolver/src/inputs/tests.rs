//! Integration tests for the full input resolution pipeline
//! (narrow → approximate → assign).

use chainfuzz::utxos::UtxoBuilder;
use serde::{Deserialize, Serialize};
use tx3_tir::compile::{CompiledTx, Compiler, Error as CompileError};
use tx3_tir::encoding::AnyTir;
use tx3_tir::model::{assets::CanonicalAssets, core::UtxoSet, v1beta0 as tir};
use tx3_tir::reduce::ArgMap;

use crate::{
    inputs::canonical::CanonicalQuery, job::ResolveJob, resolve_tx, resolve_tx_with_options,
    test_utils as mock, Error, ResolveOptions, UtxoStore,
};

fn new_input_query(
    address: &mock::KnownAddress,
    naked_amount: Option<u64>,
    other_assets: Vec<(mock::KnownAsset, u64)>,
    many: bool,
    collateral: bool,
) -> CanonicalQuery {
    let naked_asset = naked_amount.map(|x| tir::AssetExpr {
        policy: tir::Expression::None,
        asset_name: tir::Expression::None,
        amount: tir::Expression::Number(x as i128),
    });

    let other_assets: Vec<tir::AssetExpr> = other_assets
        .into_iter()
        .map(|(asset, amount)| tir::AssetExpr {
            policy: tir::Expression::Bytes(asset.policy().as_slice().to_vec()),
            asset_name: tir::Expression::Bytes(asset.name().to_vec()),
            amount: tir::Expression::Number(amount as i128),
        })
        .collect();

    let all_assets = naked_asset.into_iter().chain(other_assets).collect();

    tir::InputQuery {
        address: tir::Expression::Address(address.to_bytes()),
        min_amount: tir::Expression::Assets(all_assets),
        r#ref: tir::Expression::None,
        many,
        collateral,
    }
    .try_into()
    .unwrap()
}

fn stub_job(queries: Vec<(String, CanonicalQuery)>) -> ResolveJob {
    let mut job = mock::stub_job_with_queries(Vec::new());
    job.set_input_queries(queries);
    job
}

async fn resolve_single<S: UtxoStore>(store: &S, name: &str, criteria: &CanonicalQuery) -> UtxoSet {
    let mut job = stub_job(vec![(name.to_string(), criteria.clone())]);
    match job.resolve_queries(store).await {
        Ok(()) => job.to_input_map().remove(name).unwrap_or_default(),
        Err(Error::InputNotResolved(..)) => UtxoSet::default(),
        Err(e) => panic!("unexpected error: {e:?}"),
    }
}

#[pollster::test]
async fn test_resolve_by_address() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, _: u64| {
            mock::utxo_with_random_amount(x, 4_000_000..5_000_000)
        },
        2..4,
    );

    for subject in mock::KnownAddress::everyone() {
        let criteria = new_input_query(&subject, None, vec![], false, false);
        let utxos = resolve_single(&store, "q", &criteria).await;

        assert_eq!(utxos.len(), 1);
        for utxo in utxos {
            assert_eq!(utxo.address, subject.to_bytes());
        }
    }
}

#[pollster::test]
async fn test_input_query_too_broad() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, _: u64| {
            mock::utxo_with_random_amount(x, 4_000_000..5_000_000)
        },
        2..4,
    );

    let empty_criteria: CanonicalQuery = tir::InputQuery {
        address: tir::Expression::None,
        min_amount: tir::Expression::None,
        r#ref: tir::Expression::None,
        many: false,
        collateral: false,
    }
    .try_into()
    .unwrap();

    let mut job = stub_job(vec![("q".to_string(), empty_criteria)]);
    let result = job.resolve_queries(&store).await;

    assert!(matches!(result, Err(Error::InputQueryTooBroad)));
}

#[pollster::test]
async fn test_resolve_anything() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, seq: u64| {
            if seq.is_multiple_of(2) {
                mock::utxo_with_random_amount(x, 4_000_000..5_000_000)
            } else {
                mock::utxo_with_random_asset(x, mock::KnownAsset::Hosky, 500..1000)
            }
        },
        2..3,
    );

    let criteria = new_input_query(&mock::KnownAddress::Alice, None, vec![], true, false);
    let utxos = resolve_single(&store, "q", &criteria).await;
    assert_eq!(utxos.len(), 1);
}

#[pollster::test]
async fn test_resolve_by_naked_amount() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, _: u64| {
            mock::utxo_with_random_amount(x, 4_000_000..5_000_000)
        },
        2..4,
    );

    // too much — no single UTxO covers it
    let criteria = new_input_query(
        &mock::KnownAddress::Alice,
        Some(6_000_000),
        vec![],
        false,
        false,
    );
    let utxos = resolve_single(&store, "q", &criteria).await;
    assert!(utxos.is_empty());

    // within range
    let criteria = new_input_query(
        &mock::KnownAddress::Alice,
        Some(4_000_000),
        vec![],
        false,
        false,
    );
    let utxos = resolve_single(&store, "q", &criteria).await;
    assert_eq!(dbg!(utxos.len()), 1);
}

#[pollster::test]
async fn test_resolve_by_asset_amount() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, _: u64| {
            mock::utxo_with_random_asset(x, mock::KnownAsset::Hosky, 500..1000)
        },
        2..4,
    );

    for address in mock::KnownAddress::everyone() {
        // single, too much
        let criteria = new_input_query(
            &address,
            None,
            vec![(mock::KnownAsset::Hosky, 1001)],
            false,
            false,
        );
        assert!(resolve_single(&store, "q", &criteria).await.is_empty());

        // many, accumulates
        let criteria = new_input_query(
            &address,
            None,
            vec![(mock::KnownAsset::Hosky, 1001)],
            true,
            false,
        );
        assert!(resolve_single(&store, "q", &criteria).await.len() > 1);

        // many, still not enough
        let criteria = new_input_query(
            &address,
            None,
            vec![(mock::KnownAsset::Hosky, 4001)],
            true,
            false,
        );
        assert!(resolve_single(&store, "q", &criteria).await.is_empty());

        // wrong asset
        let criteria = new_input_query(
            &address,
            None,
            vec![(mock::KnownAsset::Snek, 500)],
            false,
            false,
        );
        assert!(resolve_single(&store, "q", &criteria).await.is_empty());

        // right asset, within range
        let criteria = new_input_query(
            &address,
            None,
            vec![(mock::KnownAsset::Hosky, 500)],
            false,
            false,
        );
        assert_eq!(resolve_single(&store, "q", &criteria).await.len(), 1);
    }
}

#[pollster::test]
async fn test_resolve_by_collateral() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, sequence: u64| {
            if sequence.is_multiple_of(2) {
                mock::utxo_with_random_amount(x, 4_000_000..5_000_000)
            } else {
                mock::utxo_with_random_asset(x, mock::KnownAsset::Hosky, 500..1000)
            }
        },
        2..4,
    );

    for address in mock::KnownAddress::everyone() {
        let criteria = new_input_query(&address, Some(1_000_000), vec![], false, true);
        let utxos = resolve_single(&store, "q", &criteria).await;

        assert_eq!(utxos.len(), 1);
        let utxo = utxos.iter().next().unwrap();
        assert_eq!(utxo.assets.keys().len(), 1);
        assert!(utxo.assets.keys().next().unwrap().is_naked());
    }
}

#[pollster::test]
async fn test_resolve_same_collateral_and_input() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, _: u64| {
            mock::utxo_with_random_amount(x, 4_000_000..5_000_000)
        },
        1..2,
    );

    for address in mock::KnownAddress::everyone() {
        let input_query = new_input_query(&address, Some(1_000_000), vec![], false, false);
        let collateral_query = new_input_query(&address, Some(1_000_000), vec![], false, true);

        let mut job = stub_job(vec![
            ("input".to_string(), input_query),
            ("collateral".to_string(), collateral_query),
        ]);
        let result = job.resolve_queries(&store).await;

        assert!(result.is_err());
    }
}

#[pollster::test]
async fn test_resolve_exclusive_assignments() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, seq: u64| {
            if seq.is_multiple_of(2) {
                mock::utxo_with_random_amount(x, 1_000..1_500)
            } else {
                mock::utxo_with_random_amount(x, 100..150)
            }
        },
        2..3,
    );

    for address in mock::KnownAddress::everyone() {
        let large_query = new_input_query(&address, Some(1_000), vec![], false, false);
        let small_query = new_input_query(&address, Some(100), vec![], false, false);

        let mut job = stub_job(vec![
            ("large".to_string(), large_query),
            ("small".to_string(), small_query),
        ]);
        job.resolve_queries(&store).await.unwrap();
        let selected = job.to_input_map();

        let large_utxos = selected.get("large").cloned().unwrap_or_default();
        let small_utxos = selected.get("small").cloned().unwrap_or_default();

        assert_eq!(large_utxos.len(), 1);
        assert_eq!(small_utxos.len(), 1);
        assert!(large_utxos.is_disjoint(&small_utxos));
    }
}

#[pollster::test]
async fn test_resolve_competing_queries() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, seq: u64| {
            if seq.is_multiple_of(2) {
                UtxoBuilder::new()
                    .with_address(x)
                    .with_naked_value(4_000_000)
                    .with_random_asset(mock::KnownAsset::Hosky, 500..501)
                    .build()
            } else {
                UtxoBuilder::new()
                    .with_address(x)
                    .with_naked_value(4_000_000)
                    .with_random_asset(mock::KnownAsset::Snek, 500..501)
                    .build()
            }
        },
        2..3,
    );

    let address = mock::KnownAddress::Alice;
    let asset_query = new_input_query(
        &address,
        None,
        vec![(mock::KnownAsset::Hosky, 1)],
        false,
        false,
    );
    let naked_query = new_input_query(&address, Some(1), vec![], false, false);

    let mut job = stub_job(vec![
        ("asset".to_string(), asset_query),
        ("naked".to_string(), naked_query),
    ]);
    job.resolve_queries(&store).await.unwrap();
    let selected = job.to_input_map();

    let asset_utxos = selected.get("asset").cloned().unwrap_or_default();
    let naked_utxos = selected.get("naked").cloned().unwrap_or_default();

    assert_eq!(asset_utxos.len(), 1);
    assert_eq!(naked_utxos.len(), 1);
    assert!(asset_utxos.is_disjoint(&naked_utxos));

    let target_asset = CanonicalAssets::from_asset(
        Some(mock::KnownAsset::Hosky.policy().as_ref()),
        Some(mock::KnownAsset::Hosky.name()),
        1,
    );
    assert!(asset_utxos
        .iter()
        .next()
        .unwrap()
        .assets
        .contains_total(&target_asset));
}

#[pollster::test]
async fn test_resolve_competing_queries_no_solution() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, _seq: u64| {
            UtxoBuilder::new()
                .with_address(x)
                .with_naked_value(4_000_000)
                .with_random_asset(mock::KnownAsset::Hosky, 500..501)
                .build()
        },
        1..2,
    );

    let address = mock::KnownAddress::Alice;
    let query_a = new_input_query(
        &address,
        None,
        vec![(mock::KnownAsset::Hosky, 1)],
        false,
        false,
    );
    let query_b = new_input_query(
        &address,
        None,
        vec![(mock::KnownAsset::Hosky, 1)],
        false,
        false,
    );

    let mut job = stub_job(vec![("a".to_string(), query_a), ("b".to_string(), query_b)]);
    let result = job.resolve_queries(&store).await;

    assert!(result.is_err());
}

#[pollster::test]
async fn test_resolve_by_naked_and_asset_amount() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, sequence: u64| {
            if sequence.is_multiple_of(2) {
                mock::utxo_with_random_amount(x, 4_000_000..5_000_000)
            } else {
                mock::utxo_with_random_asset(x, mock::KnownAsset::Hosky, 500..1000)
            }
        },
        2..3,
    );

    let criteria = new_input_query(
        &mock::KnownAddress::Alice,
        Some(4_000_000),
        vec![(mock::KnownAsset::Hosky, 500)],
        true,
        false,
    );

    let utxos = resolve_single(&store, "q", &criteria).await;
    assert!(utxos.len() == 2);
}

#[pollster::test]
async fn test_cross_query_pool_doesnt_leak_wrong_address() {
    let store = mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, seq: u64| {
            if x.to_bytes() == mock::KnownAddress::Bob.to_bytes() && seq.is_multiple_of(2) {
                UtxoBuilder::new()
                    .with_address(x)
                    .with_naked_value(4_000_000)
                    .with_random_asset(mock::KnownAsset::Hosky, 1..2)
                    .build()
            } else {
                mock::utxo_with_random_amount(x, 4_000_000..5_000_000)
            }
        },
        2..3,
    );

    let addr_a = mock::KnownAddress::Alice;
    let addr_b = mock::KnownAddress::Bob;

    let query_a = new_input_query(
        &addr_a,
        None,
        vec![(mock::KnownAsset::Hosky, 1)],
        false,
        false,
    );
    let query_b = new_input_query(&addr_b, Some(1_000_000), vec![], false, false);

    let mut job = stub_job(vec![("a".to_string(), query_a), ("b".to_string(), query_b)]);
    let result = job.resolve_queries(&store).await;

    assert!(result.is_err());
}

// ---------------------------------------------------------------------------
// Collateral sizing
// ---------------------------------------------------------------------------

/// A TIR whose only input query is a collateral block declaring
/// `min_amount: fees` — the shape every real `.tx3` collateral block lowers to.
fn collateral_only_tir(address: &mock::KnownAddress, fees: tir::Expression) -> AnyTir {
    let query = tir::InputQuery {
        address: tir::Expression::Address(address.to_bytes()),
        min_amount: fees.clone(),
        r#ref: tir::Expression::None,
        many: false,
        collateral: true,
    };

    AnyTir::V1Beta0(tir::Tx {
        fees,
        references: vec![],
        inputs: vec![],
        outputs: vec![],
        validity: None,
        mints: vec![],
        burns: vec![],
        adhoc: vec![],
        collateral: vec![tir::Collateral {
            utxos: tir::Expression::EvalParam(Box::new(tir::Param::ExpectInput(
                "collateral".to_string(),
                query,
            ))),
        }],
        signers: None,
        metadata: vec![],
    })
}

/// Two naked UTxOs per address: one that covers the fee but not 150% of it, and
/// one that covers both.
fn store_with_tight_and_ample_utxos() -> mock::MockStore {
    mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, sequence: u64| {
            if sequence.is_multiple_of(2) {
                mock::utxo_with_random_amount(x, 2_500_000..2_500_001)
            } else {
                mock::utxo_with_random_amount(x, 4_000_000..4_000_001)
            }
        },
        2..3,
    )
}

async fn resolve_collateral(
    store: &mock::MockStore,
    address: &mock::KnownAddress,
    fees: u64,
    collateral_percentage: u64,
) -> Result<UtxoSet, Error> {
    let mut job = mock::stub_job_with_queries(Vec::new());
    job.fees = fees;
    job.collateral_percentage = collateral_percentage;

    let declared_min = tir::Expression::Assets(vec![tir::AssetExpr {
        policy: tir::Expression::None,
        asset_name: tir::Expression::None,
        amount: tir::Expression::Number(fees as i128),
    }]);

    let tir = collateral_only_tir(address, declared_min);
    job.resolve_inputs(tir, store).await?;

    Ok(job.to_input_map().remove("collateral").unwrap_or_default())
}

#[pollster::test]
async fn test_collateral_sized_from_percentage_of_fee() {
    let store = store_with_tight_and_ample_utxos();
    let fees = 2_000_000;

    for address in mock::KnownAddress::everyone() {
        // The TIR only asks for `fees`, so a 2.5 ADA UTxO would satisfy it —
        // and the ledger would then reject the tx for insufficient collateral.
        let utxos = resolve_collateral(&store, &address, fees, 150)
            .await
            .expect("collateral should resolve");

        assert_eq!(utxos.len(), 1);
        assert!(
            utxos.total_assets().naked_amount().unwrap() >= 3_000_000,
            "selected collateral must cover 150% of the fee"
        );
    }
}

/// Every UTxO holds 2.5 ADA: enough for a 2 ADA fee at 100%, short of it at
/// 150%.
fn store_with_tight_utxos_only() -> mock::MockStore {
    mock::seed_random_memory_store(
        |_: &mock::FuzzTxoRef, x: &mock::KnownAddress, _: u64| {
            mock::utxo_with_random_amount(x, 2_500_000..2_500_001)
        },
        2..3,
    )
}

#[pollster::test]
async fn test_collateral_percentage_is_configurable() {
    let store = store_with_tight_utxos_only();
    let fees = 2_000_000;

    for address in mock::KnownAddress::everyone() {
        // The same pool that fails at 150% resolves at 100%, so the floor
        // really is driven by the option rather than hardcoded.
        let utxos = resolve_collateral(&store, &address, fees, 100)
            .await
            .expect("collateral should resolve at 100%");

        assert_eq!(utxos.len(), 1);
        assert!(utxos.total_assets().naked_amount().unwrap() >= fees as i128);
    }
}

#[pollster::test]
async fn test_collateral_short_of_percentage_does_not_resolve() {
    // Every candidate covers the fee but none covers 150% of it: resolution
    // must fail loudly rather than emit a tx the ledger will reject.
    let store = store_with_tight_utxos_only();

    for address in mock::KnownAddress::everyone() {
        let result = resolve_collateral(&store, &address, 2_000_000, 150).await;

        assert!(
            matches!(result, Err(Error::InputNotResolved(..))),
            "expected InputNotResolved, got {result:?}"
        );
    }
}

#[pollster::test]
async fn test_collateral_untouched_on_the_zero_fee_pass() {
    // The first eval pass runs with fee 0; sizing must not narrow the query
    // there, otherwise the loop never gets a fee to size against.
    let store = store_with_tight_and_ample_utxos();

    for address in mock::KnownAddress::everyone() {
        let utxos = resolve_collateral(&store, &address, 0, 150)
            .await
            .expect("collateral should resolve on the zero-fee pass");

        assert_eq!(utxos.len(), 1);
    }
}

/// Charges a flat 2 ADA and returns the lovelace of the tx's collateral as the
/// payload.
#[derive(Serialize, Deserialize)]
struct FlatFeeCompiler;

impl Compiler for FlatFeeCompiler {
    type Expression = tir::Expression;
    type CompilerOp = tir::CompilerOp;

    fn compile(&mut self, tir: &AnyTir) -> Result<CompiledTx, CompileError> {
        let AnyTir::V1Beta0(tx) = tir;

        let tir::Expression::UtxoSet(utxos) = &tx.collateral[0].utxos else {
            panic!("collateral should be resolved, got {:?}", tx.collateral);
        };

        let lovelace = utxos.total_assets().naked_amount().unwrap();

        Ok(CompiledTx {
            payload: lovelace.to_be_bytes().to_vec(),
            hash: vec![],
            fee: 2_000_000,
            ex_units: 0,
        })
    }

    fn reduce_op(&self, _: Self::CompilerOp) -> Result<Self::Expression, tx3_tir::reduce::Error> {
        unreachable!("the tx has no compiler ops")
    }
}

/// A collateral block declaring `min_amount: fees`, before any fee is known.
fn unresolved_collateral_tir(address: &mock::KnownAddress) -> AnyTir {
    let fees = tir::Expression::EvalParam(Box::new(tir::Param::ExpectFees));
    collateral_only_tir(address, fees)
}

fn collateral_lovelace(tx: CompiledTx) -> i128 {
    i128::from_be_bytes(tx.payload.try_into().unwrap())
}

#[pollster::test]
async fn test_resolve_tx_sizes_collateral_from_the_compiled_fee() {
    let mixed = store_with_tight_and_ample_utxos();
    let tight = store_with_tight_utxos_only();

    for address in mock::KnownAddress::everyone() {
        let tx = unresolved_collateral_tir(&address);
        let args = ArgMap::new();

        let resolved = resolve_tx(tx.clone(), &args, &mut FlatFeeCompiler, &mixed, 3)
            .await
            .expect("the 4 ADA UTxO covers 150% of the fee");
        assert_eq!(collateral_lovelace(resolved), 4_000_000);

        let refused = resolve_tx(tx, &args, &mut FlatFeeCompiler, &tight, 3).await;
        assert!(
            matches!(refused, Err(Error::InputNotResolved(..))),
            "2.5 ADA is short of 150% of the fee, got {refused:?}"
        );
    }
}

#[pollster::test]
async fn test_resolve_tx_with_options_honours_the_collateral_percentage() {
    let mixed = store_with_tight_and_ample_utxos();
    let tight = store_with_tight_utxos_only();

    let options = |collateral_percentage| ResolveOptions {
        collateral_percentage,
        ..Default::default()
    };

    for address in mock::KnownAddress::everyone() {
        let tx = unresolved_collateral_tir(&address);
        let args = ArgMap::new();

        let resolved = resolve_tx_with_options(
            tx.clone(),
            &args,
            &mut FlatFeeCompiler,
            &tight,
            &options(100),
        )
        .await
        .expect("2.5 ADA covers 100% of the fee");
        assert_eq!(collateral_lovelace(resolved), 2_500_000);

        // 250% of the fee is 5 ADA. The default accepts the 4 ADA UTxO.
        let refused =
            resolve_tx_with_options(tx, &args, &mut FlatFeeCompiler, &mixed, &options(250)).await;
        assert!(
            matches!(refused, Err(Error::InputNotResolved(..))),
            "4 ADA is short of 250% of the fee, got {refused:?}"
        );
    }
}
