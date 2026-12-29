package io.github.thanospapapetrou.funcky.runtime;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpandedReference;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.prelude.Booleans;
import io.github.thanospapapetrou.funcky.runtime.types.FunckySimpleType;

public final class FunckyBoolean extends FunckyValue {
    public static final FunckyBoolean FALSE = new FunckyBoolean(false);
    public static final FunckyBoolean TRUE = new FunckyBoolean(true);

    private final boolean value;

    private FunckyBoolean(final boolean value) {
        this.value = value;
    }

    public boolean getValue() {
        return value;
    }

    @Override
    public FunckySimpleType getType() {
        return FunckySimpleType.BOOLEAN;
    }

    @Override
    public FunckyExpression toExpression() {
        return new FunckyExpandedReference(Booleans.class, Boolean.toString(value));
    }

    @Override
    public int compareTo(final FunckyValue value) {
        return (value instanceof FunckyBoolean bool) ? Boolean.compare(this.value, bool.value) : super.compareTo(value);
    }

    @Override
    public int hashCode() {
        return Boolean.hashCode(value);
    }
}
