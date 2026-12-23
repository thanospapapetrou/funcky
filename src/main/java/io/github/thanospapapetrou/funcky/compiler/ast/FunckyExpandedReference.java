package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import javax.script.ScriptContext;
import javax.script.ScriptException;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public final class FunckyExpandedReference<T extends FunckyValue<T>> extends FunckyReference<T> {
    private final URI namespace;

    public FunckyExpandedReference(final FunckyEngine engine, final URI file, final int line, final int column,
            final URI namespace, final String name) {
        super(engine, file, line, column, name);
        this.namespace = namespace;
    }

    @Override
    public FunckyType<T> getType() {
        return null; // TODO
    }

    @Override
    public FunckyValue<T> eval(final ScriptContext context) throws ScriptException {
        return null; // TODO
    }

    @Override
    public String toString() {
        return name; // TODO
    }
}
