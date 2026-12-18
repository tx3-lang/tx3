//! Canonical representation of input queries.

use std::collections::HashSet;

use tx3_tir::model::v1beta0 as tir;
use tx3_tir::model::{assets::CanonicalAssets, core::UtxoRef};

use crate::Error;

macro_rules! data_or_bail {
    ($expr:expr, bytes) => {
        $expr
            .as_bytes()
            .ok_or(Error::ExpectedData("bytes".to_string(), $expr.clone()))
    };

    ($expr:expr, number) => {
        $expr
            .as_number()
            .ok_or(Error::ExpectedData("number".to_string(), $expr.clone()))?
    };

    ($expr:expr, assets) => {
        $expr
            .as_assets()
            .ok_or(Error::ExpectedData("assets".to_string(), $expr.clone()))
    };

    ($expr:expr, utxo_refs) => {
        $expr
            .as_utxo_refs()
            .ok_or(Error::ExpectedData("utxo refs".to_string(), $expr.clone()))
    };
}

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize)]
pub struct CanonicalQuery {
    pub address: Option<Vec<u8>>,
    pub min_amount: Option<CanonicalAssets>,
    pub refs: HashSet<UtxoRef>,
    pub support_many: bool,
    pub collateral: bool,
}

impl std::fmt::Display for CanonicalQuery {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "CanonicalQuery {{")?;

        if let Some(address) = &self.address {
            write!(f, "address: {}", hex::encode(address))?;
        }

        if let Some(min_amount) = &self.min_amount {
            write!(f, "min_amount: {}", min_amount)?;
        }

        for (i, ref_) in self.refs.iter().enumerate() {
            write!(f, "ref[{}]:{}#{}", i, hex::encode(&ref_.txid), ref_.index)?;
        }

        write!(f, "support_many: {:?}", self.support_many)?;
        write!(f, "for_collateral: {:?}", self.collateral)?;
        write!(f, "}}")
    }
}

impl TryFrom<tir::InputQuery> for CanonicalQuery {
    type Error = Error;

    fn try_from(query: tir::InputQuery) -> Result<Self, Self::Error> {
        let address = query
            .address
            .as_option()
            .map(|x| data_or_bail!(x, bytes))
            .transpose()?
            .map(Vec::from);

        let min_amount = query
            .min_amount
            .as_option()
            .map(|x| data_or_bail!(x, assets))
            .transpose()?
            .map(|x| CanonicalAssets::from(Vec::from(x)));

        let refs = query
            .r#ref
            .as_option()
            .map(|x| data_or_bail!(x, utxo_refs))
            .transpose()?
            .map(|x| HashSet::from_iter(x.iter().cloned()))
            .unwrap_or_default();

        Ok(Self {
            address,
            min_amount,
            refs,
            support_many: query.many,
            collateral: query.collateral,
        })
    }
}

impl CanonicalQuery {
    /// Raise `min_amount` so every positive asset entry in `floor` is met,
    /// leaving higher and unrelated asset requirements untouched.
    pub fn raise_min_amount(&mut self, floor: &CanonicalAssets) {
        let mut delta = CanonicalAssets::empty();

        for (class, &min) in floor.iter() {
            if min <= 0 {
                continue;
            }

            let current = self
                .min_amount
                .as_ref()
                .and_then(|x| x.asset_amount(class))
                .unwrap_or(0);

            if current < min {
                delta =
                    delta + CanonicalAssets::from_class_and_amount(class.clone(), min - current);
            }
        }

        if delta.is_empty() {
            return;
        }

        self.min_amount = Some(match self.min_amount.take() {
            Some(existing) => existing + delta,
            None => delta,
        });
    }
}

/// Minimum native-asset amount that the collateral inputs of a tx paying `fees`
/// must hold for the given `percentage`: `ceil(fees * pct / 100)`. Rounds up so
/// a fractional unit never falls short.
pub fn required_collateral(fees: u64, percentage: u64) -> i128 {
    let required = (fees as u128 * percentage as u128).div_ceil(100);
    required as i128
}

#[cfg(test)]
mod tests {
    use super::*;

    fn naked(amount: i128) -> CanonicalAssets {
        CanonicalAssets::from_naked_amount(amount)
    }

    fn collateral_query(min_amount: Option<CanonicalAssets>) -> CanonicalQuery {
        CanonicalQuery {
            address: None,
            min_amount,
            refs: HashSet::new(),
            support_many: false,
            collateral: true,
        }
    }

    #[test]
    fn required_collateral_scales_by_percentage() {
        assert_eq!(required_collateral(200_000, 150), 300_000);
        assert_eq!(required_collateral(1_000_000, 100), 1_000_000);
        assert_eq!(required_collateral(0, 150), 0);
    }

    #[test]
    fn required_collateral_rounds_up() {
        // 3 * 150 / 100 = 4.5 — a short collateral balance is rejected,
        // so the fractional unit has to round up.
        assert_eq!(required_collateral(3, 150), 5);
        assert_eq!(required_collateral(1, 150), 2);
    }

    #[test]
    fn raise_min_amount_widens_a_short_requirement() {
        let mut query = collateral_query(Some(naked(200_000)));
        query.raise_min_amount(&naked(300_000));

        assert_eq!(query.min_amount.unwrap().naked_amount(), Some(300_000));
    }

    #[test]
    fn raise_min_amount_never_narrows() {
        let mut query = collateral_query(Some(naked(5_000_000)));
        query.raise_min_amount(&naked(300_000));

        assert_eq!(query.min_amount.unwrap().naked_amount(), Some(5_000_000));
    }

    #[test]
    fn raise_min_amount_sets_an_absent_requirement() {
        let mut query = collateral_query(None);
        query.raise_min_amount(&naked(300_000));

        assert_eq!(query.min_amount.unwrap().naked_amount(), Some(300_000));
    }

    #[test]
    fn raise_min_amount_is_a_noop_for_non_positive_or_empty_floor() {
        let mut query = collateral_query(None);
        query.raise_min_amount(&CanonicalAssets::empty());
        assert!(query.min_amount.is_none());

        query.raise_min_amount(&naked(0));
        assert!(query.min_amount.is_none());

        query.raise_min_amount(&naked(-5));
        assert!(query.min_amount.is_none());
    }

    #[test]
    fn raise_min_amount_leaves_other_assets_alone() {
        let hosky = CanonicalAssets::from_defined_asset(b"policy", b"hosky", 42);
        let mut query = collateral_query(Some(naked(200_000) + hosky.clone()));
        query.raise_min_amount(&naked(300_000));

        let out = query.min_amount.unwrap();
        assert_eq!(out.naked_amount(), Some(300_000));
        assert_eq!(out.asset_amount2(b"policy", b"hosky"), Some(42));
    }

    #[test]
    fn raise_min_amount_handles_multiple_asset_classes() {
        let token_a = CanonicalAssets::from_defined_asset(b"policy", b"token_a", 50);
        let token_b = CanonicalAssets::from_defined_asset(b"policy", b"token_b", 100);
        let unrelated = CanonicalAssets::from_defined_asset(b"policy", b"other", 7);
        let mut query = collateral_query(Some(
            naked(500_000)
                + CanonicalAssets::from_defined_asset(b"policy", b"token_a", 10)
                + unrelated,
        ));

        let floor = naked(300_000) + token_a + token_b;
        query.raise_min_amount(&floor);

        let out = query.min_amount.unwrap();
        assert_eq!(out.naked_amount(), Some(500_000));
        assert_eq!(out.asset_amount2(b"policy", b"token_a"), Some(50));
        assert_eq!(out.asset_amount2(b"policy", b"token_b"), Some(100));
        assert_eq!(out.asset_amount2(b"policy", b"other"), Some(7));
    }
}
