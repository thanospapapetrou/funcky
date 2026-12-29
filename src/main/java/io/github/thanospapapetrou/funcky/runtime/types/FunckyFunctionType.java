package io.github.thanospapapetrou.funcky.runtime.types;

import java.util.HashSet;
import java.util.Map;
import java.util.Set;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyApplication;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpandedReference;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLiteral;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyReference;
import io.github.thanospapapetrou.funcky.runtime.prelude.Types;

public final class FunckyFunctionType extends FunckyType {
    private final FunckyExpression domain;
    private final FunckyExpression range;

    public FunckyFunctionType(final FunckyExpression domain, final FunckyExpression range) {
        this.domain = domain;
        this.range = range;
    }

    public FunckyExpression getDomain() {
        return domain;
    }

    public FunckyExpression getRange() {
        return range;
    }

    @Override
    public FunckyExpression toExpression() {
        return new FunckyApplication(new FunckyApplication(new FunckyExpandedReference(Types.class, "Function"),
                domain), range);
    }

    @Override
    protected Set<FunckyTypeVariable> getTypeVariables() {
        final Set<FunckyTypeVariable> variables =
                new HashSet<>(((FunckyType) domain.eval((ScriptContext) null)).getTypeVariables());
        variables.addAll(((FunckyType) range.eval((ScriptContext) null)).getTypeVariables());
        return variables;
    }

    @Override
    protected FunckyType bind(final Map<FunckyTypeVariable, FunckyType> bindings) {
        return new FunckyFunctionType(
                new FunckyLiteral(((FunckyType) domain.eval((ScriptContext) null)).bind(bindings)),
                new FunckyLiteral(((FunckyType) range.eval((ScriptContext) null)).bind(bindings)));
    }
}
