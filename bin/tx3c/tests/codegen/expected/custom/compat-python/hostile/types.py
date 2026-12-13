# Named types for the protocol's custom (record / variant) types.
@dataclass
class Memo:
    pass



@dataclass
class TransferParams:
    """Arguments for the transfer transaction."""

    memo: Memo
    quantity: int


