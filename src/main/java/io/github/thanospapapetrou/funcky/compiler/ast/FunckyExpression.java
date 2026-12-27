package io.github.thanospapapetrou.funcky.compiler.ast;

import java.net.URI;

import javax.script.CompiledScript;
import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.compiler.linker.exceptions.IllegalApplicationException;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public abstract sealed class FunckyExpression extends CompiledScript
        permits FunckyLiteral, FunckyReference, FunckyApplication {
    private final FunckyEngine engine;
    private final URI file;
    private final int line;
    private final int column;

    protected FunckyExpression(final FunckyEngine engine, final URI file, final int line, final int column) {
        this.engine = engine;
        this.file = file;
        this.line = line;
        this.column = column;
    }

    @Override
    public FunckyEngine getEngine() {
        return engine;
    }

    public URI getFile() {
        return file;
    }

    public int getLine() {
        return line;
    }

    public int getColumn() {
        return column;
    }

    public abstract FunckyType getType() throws IllegalApplicationException;

    @Override
    public abstract FunckyValue eval(final ScriptContext context);
}
