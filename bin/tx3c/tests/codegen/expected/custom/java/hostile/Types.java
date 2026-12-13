public record Memo(String value) {
    /** Converts this value to the SDK's canonical tagged argument. */
    public land.tx3.sdk.ArgValue toArgValue() {
        return land.tx3.sdk.ArgValue.string(value);
    }
}

public record TransferParams(java.math.BigInteger quantity, Memo memo) {}


TxBuilder transfer(TransferParams args);
