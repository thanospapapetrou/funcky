package io.github.thanospapapetrou.funcky.compiler.ast;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.runtime.FunckyFunction;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public final class FunckyApplication<D extends FunckyValue<D>, R extends FunckyValue<R>> extends FunckyExpression<R> {
    private static final String FORMAT_APPLICATION = "%1$s %2$s";
    private static final String FORMAT_NESTED_APPLICATION = "%1$s (%2$s)";

    private final FunckyExpression<FunckyFunction<D, R>> function;
    private final FunckyExpression<D> argument;

    public FunckyApplication(final FunckyExpression<FunckyFunction<D, R>> function,
            final FunckyExpression<D> argument) {
        super(function.getEngine(), function.getFile(), function.getLine(), function.getColumn());
        this.function = function;
        this.argument = argument;
    }

    public FunckyExpression<FunckyFunction<D, R>> getFunction() {
        return function;
    }

    public FunckyExpression<D> getArgument() {
        return argument;
    }

    @Override
    public FunckyType<R> getType() {
        // return function.getType().getRange(); // TODO unify
        return null;
    }

    @Override
    public R eval(final ScriptContext context) {
        return function.eval((ScriptContext) null).apply(argument);
    }

    @Override
    public String toString() {
        return (((argument instanceof FunckyApplication<?, ?>) || ((argument instanceof FunckyLiteral<?> literal)
                && (literal.eval((ScriptContext) null).toExpression() instanceof FunckyApplication)))
                ? FORMAT_NESTED_APPLICATION : FORMAT_APPLICATION).formatted(function, argument);
    }
}
