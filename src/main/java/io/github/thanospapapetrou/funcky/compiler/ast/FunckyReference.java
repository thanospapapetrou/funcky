package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.FunckyFactory;
import io.github.thanospapapetrou.funcky.compiler.FunckyCompilationException;
import io.github.thanospapapetrou.funcky.compiler.linker.LinkedScript;
import io.github.thanospapapetrou.funcky.compiler.linker.exceptions.IllegalApplicationException;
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
    public FunckyType getType() throws FunckyCompilationException {
        return getExpression().getType();
    }

    @Override
    public FunckyValue eval(final ScriptContext context) {
        try {
            return getExpression().eval((ScriptContext) null);
        } catch (final FunckyCompilationException e) {
            throw new RuntimeException(e); // TODO
        }
    }

    protected abstract URI getNamespace();

    protected FunckyExpression getExpression() throws FunckyCompilationException {
        if (LinkedScript.getScript(getNamespace()) == null) {
            engine.compile(getNamespace());
        }
        return LinkedScript.getScript(getNamespace()).definitions().get(name);
    }
}
