package io.github.thanospapapetrou.funcky.runtime.prelude;

import java.util.List;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyApplication;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLiteral;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyFunctionType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public final class Combinators extends FunckyLibrary {
    private final FunckyTypeVariable a = new FunckyTypeVariable();
    private final FunckyTypeVariable b = new FunckyTypeVariable();
    private final FunckyTypeVariable c = new FunckyTypeVariable();
    public final HigherOrderFunction s = new HigherOrderFunction(
            new FunckyFunctionType(new FunckyLiteral(a), new FunckyLiteral(new FunckyFunctionType(new FunckyLiteral(b),
                    new FunckyLiteral(c)))), new FunckyFunctionType(new FunckyLiteral(a), new FunckyLiteral(b)), a, c) {
        @Override
        public FunckyValue apply(final List<FunckyExpression> arguments) {
            return new FunckyApplication(new FunckyApplication(arguments.get(0), arguments.get(2)),
                    new FunckyApplication(arguments.get(1), arguments.get(2))).eval((ScriptContext) null);
        }
    };
    public final HigherOrderFunction k = new HigherOrderFunction(a, b, a) {
        @Override
        public FunckyValue apply(final List<FunckyExpression> arguments) {
            return arguments.getFirst().eval((ScriptContext) null);
        }
    };
}
