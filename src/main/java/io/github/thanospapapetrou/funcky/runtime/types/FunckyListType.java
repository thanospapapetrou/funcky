package io.github.thanospapapetrou.funcky.runtime.types;

import io.github.thanospapapetrou.funcky.runtime.FunckyCharacter;
import io.github.thanospapapetrou.funcky.runtime.FunckyList;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;

public final class FunckyListType<T extends FunckyValue<T>> extends FunckyType<FunckyList<T>> {
    public static final FunckyListType<FunckyCharacter> STRING = new FunckyListType<>(FunckySimpleType.CHARACTER);

    private final FunckyType<T> element;

    public FunckyListType(final FunckyType<T> element) {
        this.element = element;
    }

    public FunckyType<T> getElement() {
        return element;
    }
}
