package io.github.thanospapapetrou.funcky.compiler.ast;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.FunckyCompilationException;
import io.github.thanospapapetrou.funcky.compiler.linker.exceptions.IllegalApplicationException;
import io.github.thanospapapetrou.funcky.runtime.FunckyFunction;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyFunctionType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public final class FunckyApplication extends FunckyExpression {
    private static final String FORMAT_APPLICATION = "%1$s %2$s";
    private static final String FORMAT_NESTED_APPLICATION = "%1$s (%2$s)";

    private final FunckyExpression function;
    private final FunckyExpression argument;

    public FunckyApplication(final FunckyExpression function, final FunckyExpression argument) {
        super(function.getEngine(), function.getFile(), function.getLine(), function.getColumn());
        this.function = function;
        this.argument = argument;
    }

    public FunckyExpression getFunction() {
        return function;
    }

    public FunckyExpression getArgument() {
        return argument;
    }

    @Override
    public FunckyType getType() throws FunckyCompilationException {
        final FunckyFunctionType type = (FunckyFunctionType) function.getType()
                .unify(new FunckyFunctionType(new FunckyLiteral(argument.getType()),
                        new FunckyLiteral(new FunckyTypeVariable())));
        if (type == null) {
            throw new IllegalApplicationException(this, function.getType(), argument.getType());
        }
        return (FunckyType) type.getRange().eval((ScriptContext) null);
    }

    @Override
    public FunckyValue eval(final ScriptContext context) {
        return ((FunckyFunction) function.eval((ScriptContext) null)).apply(argument);
    }

    @Override
    public String toString() {
        return (((argument instanceof FunckyApplication) || ((argument instanceof FunckyLiteral literal)
                && (literal.eval((ScriptContext) null).toExpression() instanceof FunckyApplication)))
                ? FORMAT_NESTED_APPLICATION : FORMAT_APPLICATION).formatted(function, argument);
    }
}
