package io.github.thanospapapetrou.funcky.runtime;

import java.util.ArrayList;
import java.util.List;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyListType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public class FunckyList<T extends FunckyValue<T>> extends FunckyValue<FunckyList<T>> {
    private static final FunckyList<?> EMPTY = new FunckyList(new FunckyTypeVariable<>(), null, null);

    private final FunckyType<T> type;
    private final FunckyExpression<T> head;
    private final FunckyExpression<FunckyList<T>> tail;

    public FunckyList(final FunckyType<T> type, final FunckyExpression<T> head,
            final FunckyExpression<FunckyList<T>> tail) {
        this.type = type;
        this.head = head;
        this.tail = tail;
    }

    public FunckyExpression<T> getHead() {
        return head;
    }

    public FunckyExpression<FunckyList<T>> getTail() {
        return tail;
    }

    @Override
    public FunckyListType<T> getType() {
        return new FunckyListType<>(type);
    }
}
