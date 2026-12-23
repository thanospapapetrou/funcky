package io.github.thanospapapetrou.funcky.runtime;

import java.util.function.Function;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyFunctionType;

public abstract non-sealed class FunckyFunction<D extends FunckyValue<D>, R extends FunckyValue<R>>
        extends FunckyValue<FunckyFunction<D, R>> implements Function<FunckyExpression<D>, FunckyValue<R>> {
    private final FunckyFunctionType<D, R> type;

    protected FunckyFunction(final FunckyFunctionType<D, R> type) {
        this.type = type;
    }

    @Override
    public abstract FunckyValue<R> apply(final FunckyExpression<D> argument);

    @Override
    public FunckyFunctionType<D, R> getType() {
        return type;
    }
}
