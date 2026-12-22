package io.github.thanospapapetrou.funcky.runtime;

import io.github.thanospapapetrou.funcky.runtime.types.FunckySimpleType;

public class FunckyBoolean extends FunckyValue<FunckyBoolean> {
    private final boolean value;

    public FunckyBoolean(final boolean value) {
        this.value = value;
    }

    @Override
    public FunckySimpleType<FunckyBoolean> getType() {
        return FunckySimpleType.BOOLEAN;
    }

    @Override
    public int compareTo(final FunckyValue<?> value) {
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
