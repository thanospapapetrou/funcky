package io.github.thanospapapetrou.funcky.runtime.types;

import java.util.List;
import java.util.stream.IntStream;

import io.github.thanospapapetrou.funcky.runtime.FunckyValue;

public class FunckyType<T> extends FunckyValue<FunckyType<?>> {
    private static final List<Class<? extends FunckyType>> ORDERING = List.of(
            FunckySimpleType.class
    );

    private static int getOrder(final FunckyType<?> type) {
        return IntStream.range(0, ORDERING.size())
                .filter(i -> ORDERING.get(i).isInstance(type))
                .findFirst()
                .orElse(-1);
    }

    @Override
    public FunckySimpleType<FunckyType<?>> getType() {
        return FunckySimpleType.TYPE;
    }

    @Override
    public int compareTo(final FunckyValue<?> value) {
        return (value instanceof FunckyType<?> type) ? Integer.compare(getOrder(this), getOrder(type))
                : super.compareTo(value);
    }
}
