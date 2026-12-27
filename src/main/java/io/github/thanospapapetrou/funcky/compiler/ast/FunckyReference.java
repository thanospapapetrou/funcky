package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public abstract sealed class FunckyReference extends FunckyExpression
        permits FunckyLocalReference, FunckyQualifiedReference, FunckyExpandedReference {
    protected final String name;

    protected FunckyReference(final FunckyEngine engine, final URI file, final int line, final int column,
            final String name) {
        super(engine, file, line, column);
        this.name = name;
    }

    @Override
    public FunckyType getType() {
        return null; // TODO
    }

    @Override
    public FunckyValue eval(final ScriptContext context) {
        return null; // TODO
    }
}
