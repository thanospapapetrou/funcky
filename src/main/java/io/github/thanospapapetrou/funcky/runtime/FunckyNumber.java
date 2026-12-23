package io.github.thanospapapetrou.funcky.runtime;

import java.math.BigDecimal;

import io.github.thanospapapetrou.funcky.runtime.types.FunckySimpleType;

public final class FunckyNumber extends FunckyValue<FunckyNumber> {
    private final BigDecimal value;

    public FunckyNumber(final BigDecimal value) {
        this.value = value;
    }

    public BigDecimal getValue() {
        return value;
    }

    @Override
    public FunckySimpleType<FunckyNumber> getType() {
        return FunckySimpleType.NUMBER;
    }

    @Override
    public int compareTo(final FunckyValue<?> value) {
        return (value instanceof FunckyNumber number) ? this.value.compareTo(number.value) : super.compareTo(value);
    }

    @Override
    public int hashCode() {
        return value.hashCode();
    }

    @Override
    public String toString() {
        return value.toString();
    }
}
