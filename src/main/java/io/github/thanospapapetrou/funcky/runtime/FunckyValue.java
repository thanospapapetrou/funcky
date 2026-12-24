package io.github.thanospapapetrou.funcky.runtime;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLiteral;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public abstract sealed class FunckyValue<T extends FunckyValue<T>> implements Comparable<FunckyValue<?>>
        permits FunckyType, FunckyBoolean, FunckyNumber, FunckyCharacter, FunckyFunction, FunckyList {
    public abstract FunckyType<T> getType();

    public FunckyExpression<T> toExpression() {
        return new FunckyLiteral<>(null, null, -1, -1, (T) this);
    }

    @Override
    public int compareTo(final FunckyValue<?> value) {
        return getType().compareTo(value.getType());
    }

    @Override
    public boolean equals(final Object object) {
        return (object instanceof FunckyValue<?> value) && (compareTo(value) == 0);
    }

    @Override
    public String toString() {
        return toExpression().toString();
    }
}
