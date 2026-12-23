package io.github.thanospapapetrou.funcky.runtime.types;

import java.util.List;
import java.util.stream.IntStream;

import io.github.thanospapapetrou.funcky.runtime.FunckyBoolean;
import io.github.thanospapapetrou.funcky.runtime.FunckyCharacter;
import io.github.thanospapapetrou.funcky.runtime.FunckyNumber;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;

public final class FunckySimpleType<T extends FunckyValue<T>> extends FunckyType<T> {
    public static final FunckySimpleType<FunckyType<?>> TYPE = new FunckySimpleType<>("Type");
    public static final FunckySimpleType<FunckyBoolean> BOOLEAN = new FunckySimpleType<>("Boolean");
    public static final FunckySimpleType<FunckyNumber> NUMBER = new FunckySimpleType<>("Number");
    public static final FunckySimpleType<FunckyCharacter> CHARACTER = new FunckySimpleType<>("Character");

    private static final List<FunckySimpleType<?>> ORDERING = List.of(TYPE, BOOLEAN, NUMBER, CHARACTER);

    private final String name;

    private static int getOrder(final FunckySimpleType<?> type) {
        return IntStream.range(0, ORDERING.size())
                .filter(i -> ORDERING.get(i).name.equals(type.name))
                .findFirst()
                .orElse(-1);
    }

    private FunckySimpleType(final String name) {
        this.name = name;
    }

    @Override
    public int compareTo(final FunckyValue<?> value) {
        return (value instanceof FunckySimpleType<?> type) ? Integer.compare(getOrder(this), getOrder(type))
                : super.compareTo(value);
    }

    @Override
    public int hashCode() {
        return name.hashCode();
    }
}
