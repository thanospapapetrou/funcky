package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import javax.script.ScriptContext;
import javax.script.ScriptException;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public class FunckyLiteral<T extends FunckyValue<T>> extends FunckyExpression<T> {
    private final FunckyValue<T> value;

    public FunckyLiteral(final FunckyEngine engine, final URI file, final int line, final int column,
            final FunckyValue<T> value) {
        super(engine, file, line, column);
        this.value = value;
    }

    @Override
    public FunckyType<T> getType() {
        return value.getType();
    }

    @Override
    public FunckyValue<T> eval(final ScriptContext context) throws ScriptException {
        return value;
    }

    @Override
    public String toString() {
        return value.toString();
    }
}
