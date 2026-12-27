package io.github.thanospapapetrou.funcky.runtime;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLiteral;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyListType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public final class FunckyList extends FunckyValue {
    public static final FunckyList EMPTY =
            new FunckyList(new FunckyListType(new FunckyLiteral(new FunckyTypeVariable())), null, null);

    private final FunckyListType type;
    private final FunckyExpression head;
    private final FunckyExpression tail;

    public FunckyList(final FunckyListType type, final FunckyExpression head, final FunckyExpression tail) {
        this.type = type;
        this.head = head;
        this.tail = tail;
    }

    public FunckyExpression getHead() {
        return head;
    }

    public FunckyExpression getTail() {
        return tail;
    }

    @Override
    public FunckyListType getType() {
        return type;
    }
}
