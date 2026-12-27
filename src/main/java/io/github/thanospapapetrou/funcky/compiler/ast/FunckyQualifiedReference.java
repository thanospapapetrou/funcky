package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.compiler.linker.LinkedScript;

public final class FunckyQualifiedReference extends FunckyReference {
    private static final String FORMAT = "%1$s.%2$s";

    private final String prefix;

    public FunckyQualifiedReference(final FunckyEngine engine, final URI file, final int line, final int column,
            final String prefix, final String name) {
        super(engine, file, line, column, name);
        this.prefix = prefix;
    }

    @Override
    public String toString() {
        return FORMAT.formatted(prefix, name);
    }

    @Override
    protected URI getNamespace() {
        return LinkedScript.getScript(file).imports().get(prefix);
    }
}
