use crate::{coercion, ChainPoint, PParams, DEFAULT_EXTRA_FEES};
use pallas::ledger::primitives::conway::{TransactionOutput, Value};
use tx3_tir::compile::Error as CompileError;
use tx3_tir::model::v1beta0 as tir;
use tx3_tir::reduce::Error;

/// Bytes the ledger adds to an output's serialized size when it computes the
/// minimum UTxO value (CIP-55).
const UTXO_ENTRY_OVERHEAD: i128 = 160;

pub fn eval_size_fees(tx: &[u8], pparams: &PParams, extra_fees: Option<u64>) -> u64 {
    tx.len() as u64 * pparams.min_fee_coefficient
        + pparams.min_fee_constant
        + extra_fees.unwrap_or(DEFAULT_EXTRA_FEES)
}

pub fn slot_to_time(slot: i128, cursor: &ChainPoint) -> i128 {
    let current_time = cursor.timestamp as i128;
    let time_diff = slot - cursor.slot as i128;
    current_time + (time_diff * 1000)
}

pub fn time_to_slot(time: i128, cursor: &ChainPoint) -> i128 {
    let current_slot = cursor.slot as i128;
    let current_time = cursor.timestamp as i128;
    let time_diff = time - current_time;
    current_slot + (time_diff / 1000)
}

/// The lovelace the ledger requires `output` to hold (CIP-55).
fn output_min_lovelace(output: &TransactionOutput<'_>, coins_per_byte: i128) -> i128 {
    let bytes = pallas::codec::minicbor::to_vec(output).unwrap().len() as i128;

    (bytes + UTXO_ENTRY_OVERHEAD) * coins_per_byte
}

/// The lovelace `output` has to be given to meet its minimum. The amount is part
/// of the size the minimum is computed from, so raising it can raise the minimum.
fn sufficient_lovelace(output: &TransactionOutput<'_>, coins_per_byte: i128) -> i128 {
    let mut output = output.clone();
    let mut lovelace = 0;

    loop {
        if let TransactionOutput::PostAlonzo(inner) = &mut output {
            match &mut inner.value {
                Value::Coin(coin) | Value::Multiasset(coin, _) => *coin = lovelace as u64,
            }
        }

        let required = output_min_lovelace(&output, coins_per_byte);

        if required <= lovelace {
            return lovelace;
        }

        lovelace = required;
    }
}

/// Fail on the first output that holds less lovelace than the ledger requires.
/// The amounts are the author's, so a short one is reported and never raised.
pub fn check_min_utxo(
    outputs: &[TransactionOutput<'_>],
    coins_per_byte: i128,
) -> Result<(), CompileError> {
    for (index, output) in outputs.iter().enumerate() {
        let TransactionOutput::PostAlonzo(inner) = output else {
            continue;
        };

        let coin = match &inner.value {
            Value::Coin(coin) => *coin,
            Value::Multiasset(coin, _) => *coin,
        };

        // The compiler casts amounts with `as u64`, which wraps a negative one;
        // casting back recovers its sign.
        let lovelace = coin as i64 as i128;

        if lovelace < output_min_lovelace(output, coins_per_byte) {
            let required = sufficient_lovelace(output, coins_per_byte);

            return Err(CompileError::ConsistencyError(format!(
                "output #{index} (counting from 0) holds {lovelace} lovelace, below the \
                 network minimum of {required} for an output of its size"
            )));
        }
    }

    Ok(())
}

// Compute min utxo lovelace according to spec
// https://cips.cardano.org/cip/CIP-55
pub fn compute_min_utxo(
    x: tir::Expression,
    tx_body: &Option<crate::TxBody>,
    coins_per_byte: i128,
) -> Result<i128, Error> {
    let index = coercion::expr_into_number(&x)?;

    if let Some(body) = tx_body {
        let utxo = body.outputs.get(index as usize).unwrap();
        Ok(output_min_lovelace(utxo, coins_per_byte))
    } else {
        Ok(crate::MIN_UTXO_BYTES * coins_per_byte)
    }
}
