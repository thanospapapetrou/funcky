package io.github.thanospapapetrou.funcky.runtime.types;

import java.util.Map;
import java.util.Set;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLiteral;

public final class FunckyListType extends FunckyType {
    public static final FunckyListType STRING = new FunckyListType(new FunckyLiteral(FunckySimpleType.CHARACTER));

    private final FunckyExpression element;

    public FunckyListType(final FunckyExpression element) {
        this.element = element;
    }

    public FunckyExpression getElement() {
        return element;
    }

    @Override
    protected Set<FunckyTypeVariable> getTypeVariables() {
        return ((FunckyType) element.eval((ScriptContext) null)).getTypeVariables();
    }

    @Override
    protected FunckyListType bind(Map<FunckyTypeVariable, FunckyType> bindings) {
        return new FunckyListType(new FunckyLiteral(((FunckyType) element.eval((ScriptContext) null)).bind(bindings)));
    }
}
