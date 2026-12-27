package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import io.github.thanospapapetrou.funcky.FunckyEngine;

public final class FunckyLocalReference extends FunckyReference {
    public FunckyLocalReference(final FunckyEngine engine, final URI file, final int line, final int column,
            final String name) {
        super(engine, file, line, column, name);
    }

    @Override
    public String toString() {
        return name;
    }

    @Override
    protected URI getNamespace() {
        return file;
    }
}
