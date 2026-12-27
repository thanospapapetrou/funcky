package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.compiler.parser.EscapeHelper;

public final class FunckyExpandedReference extends FunckyReference {
    private static final String FORMAT = "\"%1$s\".%2$s";

    private final URI namespace;

    public FunckyExpandedReference(final FunckyEngine engine, final URI file, final int line, final int column,
            final URI namespace, final String name) {
        super(engine, file, line, column, name);
        this.namespace = namespace;
    }

    @Override
    public String toString() {
        return FORMAT.formatted(EscapeHelper.escape(namespace.toString()), name);
    }

    @Override
    protected URI getNamespace() {
        return namespace;
    }
}
