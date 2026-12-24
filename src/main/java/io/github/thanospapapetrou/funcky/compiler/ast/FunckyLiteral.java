package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public final class FunckyLiteral<T extends FunckyValue<T>> extends FunckyExpression<T> {
    private final T value;

    public FunckyLiteral(final FunckyEngine engine, final URI file, final int line, final int column,
            final T value) {
        super(engine, file, line, column);
        this.value = value;
    }

    @Override
    public FunckyType<T> getType() {
        return value.getType();
    }

    @Override
    public T eval(final ScriptContext context) {
        return value;
    }

    @Override
    public String toString() {
        return value.toString();
    }
}
