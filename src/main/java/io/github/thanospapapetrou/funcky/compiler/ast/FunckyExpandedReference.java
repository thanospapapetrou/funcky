package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.FunckyFactory;
import io.github.thanospapapetrou.funcky.compiler.FunckyCompilationException;
import io.github.thanospapapetrou.funcky.compiler.linker.Linker;
import io.github.thanospapapetrou.funcky.compiler.parser.EscapeHelper;
import io.github.thanospapapetrou.funcky.runtime.prelude.FunckyLibrary;

public final class FunckyExpandedReference extends FunckyReference {
    private static final String FORMAT = "\"%1$s\".%2$s";

    private final URI namespace;

    public FunckyExpandedReference(final FunckyEngine engine, final URI file, final int line, final int column,
            final URI namespace, final String name) {
        super(engine, file, line, column, name);
        this.namespace = namespace;
    }

    public FunckyExpandedReference(final Class<? extends FunckyLibrary> library, final String name) {
        this(null, null, -1, -1, FunckyLibrary.getNamespace(library), name);
    }

    @Override
    public String toString() {
        return FORMAT.formatted(EscapeHelper.escape(namespace.toString()), name);
    }

    @Override
    protected URI getNamespace() {
        return namespace;
    }

    @Override
    protected FunckyExpression getExpression() throws FunckyCompilationException {
        try {
            return namespace.getScheme().equals(FunckyFactory.CONTEXT.getAttribute(FunckyEngine.PARAMETER_SCHEME_NATIVE,
                    ScriptContext.GLOBAL_SCOPE))
                    ? new FunckyLiteral(engine, file, line, column, Linker.getNative(namespace, name))
                    : super.getExpression(); // TODO move to super
        } catch (final ReflectiveOperationException e) {
            throw new RuntimeException(e); // TODO compilation exception
        }
    }
}
