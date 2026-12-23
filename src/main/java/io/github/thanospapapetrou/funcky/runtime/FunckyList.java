package io.github.thanospapapetrou.funcky.runtime;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyListType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public final class FunckyList<T extends FunckyValue<T>> extends FunckyValue<FunckyList<T>> {
    private static final FunckyTypeVariable<?> A = new FunckyTypeVariable<>();
    public static final FunckyList<?> EMPTY = new FunckyList<>(A, null, null);

    private final FunckyType<T> element; // TODO type
    private final FunckyExpression<T> head;
    private final FunckyExpression<FunckyList<T>> tail;

    public FunckyList(final FunckyType<T> element, final FunckyExpression<T> head,
            final FunckyExpression<FunckyList<T>> tail) {
        this.element = element;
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
        return new FunckyListType<>(element);
    }
}
