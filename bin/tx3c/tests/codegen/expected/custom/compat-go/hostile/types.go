// Named types for the protocol's custom (record / variant) types.
type Memo struct {
}


// TransferParams holds the arguments for the transfer transaction.
type TransferParams struct {
	Memo Memo `json:"memo"`
	Quantity int64 `json:"quantity"`
}

