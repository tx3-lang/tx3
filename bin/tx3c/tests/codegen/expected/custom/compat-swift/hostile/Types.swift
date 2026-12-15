import BigInt
import Tx3SDK

public typealias Memo = ArgValue

public struct TransferParams: Sendable {
    public let quantity: BigInt
    public let memo: Memo

    public init(quantity: BigInt, memo: Memo) {
        self.quantity = quantity
        self.memo = memo
    }

    /// The canonical argument value of this record.
    public var argValue: ArgValue {
        ArgValue.structure(
            constructor: 0,
            fields: [
                ArgValue.integer(quantity),
                memo,
            ]
        )
    }
}
