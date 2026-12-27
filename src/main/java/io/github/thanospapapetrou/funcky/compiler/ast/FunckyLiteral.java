package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public final class FunckyLiteral extends FunckyExpression {
    private final FunckyValue value;

    public FunckyLiteral(final FunckyEngine engine, final URI file, final int line, final int column,
            final FunckyValue value) {
        super(engine, file, line, column);
        this.value = value;
    }

    public FunckyLiteral(final FunckyValue value) {
        this(null, null, -1, -1, value);
    }

    @Override
    public FunckyType getType() {
        return value.getType();
    }

    @Override
    public FunckyValue eval(final ScriptContext context) {
        return value;
    }

    @Override
    public String toString() {
        return value.toString();
    }
}
