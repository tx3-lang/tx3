// Named types for the protocol's custom (record / variant) types.
#[derive(Debug, Clone, Serialize)]
pub struct Memo {
}


/// Arguments for the transfer transaction.
#[derive(Debug, Clone, Serialize)]
pub struct TransferParams {
    pub memo: Memo,
    pub quantity: i64,
}

