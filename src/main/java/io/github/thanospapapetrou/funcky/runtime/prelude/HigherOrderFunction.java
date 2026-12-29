package io.github.thanospapapetrou.funcky.runtime.prelude;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.FunckyCompilationException;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyApplication;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpandedReference;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLiteral;
import io.github.thanospapapetrou.funcky.runtime.FunckyFunction;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyFunctionType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public abstract class HigherOrderFunction extends FunckyFunction {
    private final int order;
    private final FunckyExpression expression;
    private final List<FunckyExpression> arguments;

    private static FunckyFunctionType getType(final FunckyType... types) {
        return new FunckyFunctionType(new FunckyLiteral(types[0]), new FunckyLiteral((types.length > 2)
                ? getType(Arrays.copyOfRange(types, 1, types.length)) : types[1]));
    }

    HigherOrderFunction(final FunckyType... types) {
        this(getType(types), types.length - 1, new FunckyExpandedReference(Commons.class, "foo"), List.of());
    }

    private HigherOrderFunction(final FunckyFunctionType type, final int order,
            final FunckyExpression expression, final List<FunckyExpression> arguments) {
        super(type);
        this.order = order;
        this.expression = expression;
        this.arguments = arguments;
    }

    public int getOrder() {
        return order;
    }

    public abstract FunckyValue apply(final List<FunckyExpression> arguments);

    @Override
    public FunckyValue apply(final FunckyExpression argument) {
        final HigherOrderFunction that = this;
        try {
        final FunckyType range = (FunckyType) ((FunckyFunctionType) that.type
                .unify(new FunckyFunctionType(new FunckyLiteral(argument.getType()),
                        new FunckyLiteral(new FunckyTypeVariable()))))
                .getRange().eval((ScriptContext) null);
        final List<FunckyExpression> arguments = new ArrayList<>(this.arguments);
        arguments.add(argument);
        return (order > 1) ? new HigherOrderFunction((FunckyFunctionType) range, order - 1,
                new FunckyApplication(that.toExpression(), argument), arguments) {
            @Override
            public FunckyValue apply(final List<FunckyExpression> arguments) {
                return that.apply(arguments);
            }
        } : apply(arguments);
        } catch (FunckyCompilationException e) {
            throw new RuntimeException(e); // TODO
        }
    }

    @Override
    public FunckyExpression toExpression() {
        return expression;
    }
}