package io.github.thanospapapetrou.funcky.runtime.prelude;

import java.util.List;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLiteral;
import io.github.thanospapapetrou.funcky.runtime.FunckyList;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyListType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public final class Lists extends FunckyLibrary {
    private static final String ERROR_HEAD = "Can not get head of empty list";
    private static final String ERROR_TAIL = "Can not get tail of empty list";

    private final FunckyTypeVariable a = new FunckyTypeVariable();
    public final HigherOrderFunction head = new HigherOrderFunction(new FunckyListType(new FunckyLiteral(a)), a) {
        @Override
        public FunckyValue apply(final List<FunckyExpression> arguments) {
            final FunckyExpression head = ((FunckyList) arguments.getFirst().eval((ScriptContext) null)).getHead();
            if (head == null) {
                throw new RuntimeException(ERROR_HEAD); // TODO
            }
            return head.eval((ScriptContext) null);
        }
    };
    public final HigherOrderFunction tail = new HigherOrderFunction(new FunckyListType(new FunckyLiteral(a)),
            new FunckyListType(new FunckyLiteral(a))) {
        @Override
        public FunckyList apply(final List<FunckyExpression> arguments) {
            final FunckyExpression tail = ((FunckyList) arguments.getFirst().eval((ScriptContext) null)).getTail();
            if (tail == null) {
                throw new RuntimeException(ERROR_TAIL); // TODO
            }
            return (FunckyList) tail.eval((ScriptContext) null);
        }
    };
//    public final HigherOrderFunction prepend = new HigherOrderFunction(new FunckyListType(new FunckyLiteral(a)), a,
//            new FunckyListType(new FunckyLiteral(a))) {
//        @Override
//        public FunckyList apply(final List<FunckyExpression> arguments) {
//            return new FunckyList(((FunckyListType) arguments.get(0).getType()
//                    .unify(LIST(arguments.get(1).getType()).apply(context))).getElement().eval(context),
//                    arguments.get(1), arguments.get(0));
//        }
//    }; // TODO
}
