package io.github.thanospapapetrou.funcky.runtime.types;

import io.github.thanospapapetrou.funcky.runtime.FunckyFunction;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;

public final class FunckyFunctionType<D extends FunckyValue<D>, R extends FunckyValue<R>>
        extends FunckyType<FunckyFunction<D, R>> {
    private final FunckyType<D> domain;
    private final FunckyType<R> range;

    public FunckyFunctionType(final FunckyType<D> domain, final FunckyType<R> range) {
        this.domain = domain;
        this.range = range;
    }

    public FunckyType<D> getDomain() {
        return domain;
    }

    public FunckyType<R> getRange() {
        return range;
    }
}
