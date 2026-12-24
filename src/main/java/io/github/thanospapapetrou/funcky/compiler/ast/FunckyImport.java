package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import io.github.thanospapapetrou.funcky.compiler.parser.EscapeHelper;

public record FunckyImport(URI file, int line, String prefix, URI namespace) {
    private static final String FORMAT = "%1$s: \"%2$s\"";

    @Override
    public String toString() {
        return FORMAT.formatted(prefix, EscapeHelper.escape(namespace.toString()));
    }
}
