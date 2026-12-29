package io.github.thanospapapetrou.funcky.runtime;

import java.util.function.Function;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyFunctionType;

public abstract non-sealed class FunckyFunction extends FunckyValue implements Function<FunckyExpression, FunckyValue> {
    protected final FunckyFunctionType type;

    protected FunckyFunction(final FunckyFunctionType type) {
        this.type = type;
    }

    @Override
    public abstract FunckyValue apply(final FunckyExpression argument);

    @Override
    public FunckyFunctionType getType() {
        return type;
    }
}
