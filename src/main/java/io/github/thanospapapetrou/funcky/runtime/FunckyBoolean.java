package io.github.thanospapapetrou.funcky.runtime;

import io.github.thanospapapetrou.funcky.runtime.types.FunckySimpleType;

public final class FunckyBoolean extends FunckyValue<FunckyBoolean> {
    public static final FunckyBoolean FALSE = new FunckyBoolean(false);
    public static final FunckyBoolean TRUE = new FunckyBoolean(true);

    private final boolean value;

    private FunckyBoolean(final boolean value) {
        this.value = value;
    }

    @Override
    public FunckySimpleType<FunckyBoolean> getType() {
        return FunckySimpleType.BOOLEAN;
    }

    @Override
    public int compareTo(final FunckyValue<?> value) {
        this.getClass();
        return (value instanceof FunckyBoolean bool) ? Boolean.compare(this.value, bool.value) : super.compareTo(value);
    }

    @Override
    public int hashCode() {
        return Boolean.hashCode(value);
    }

    @Override
    public String toString() {
        return Boolean.toString(value);
    }
}
