package io.github.thanospapapetrou.funcky.runtime.types;

import java.net.URI;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.stream.IntStream;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpandedReference;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.prelude.Types;

public final class FunckySimpleType extends FunckyType {
    public static final FunckySimpleType TYPE = new FunckySimpleType("Type");
    public static final FunckySimpleType BOOLEAN = new FunckySimpleType("Boolean");
    public static final FunckySimpleType NUMBER = new FunckySimpleType("Number");
    public static final FunckySimpleType CHARACTER = new FunckySimpleType("Character");
    private static final List<FunckySimpleType> ORDERING = List.of(TYPE, BOOLEAN, NUMBER, CHARACTER);

    private final String name;

    private static int getOrder(final FunckySimpleType type) {
        return IntStream.range(0, ORDERING.size())
                .filter(i -> ORDERING.get(i).name.equals(type.name))
                .findFirst()
                .orElse(-1);
    }

    private FunckySimpleType(final String name) {
        this.name = name;
    }

    @Override
    public FunckyExpression toExpression() {
        return new FunckyExpandedReference(Types.class, name);
    }

    @Override
    public int compareTo(final FunckyValue value) {
        return (value instanceof FunckySimpleType type) ? Integer.compare(getOrder(this), getOrder(type))
                : super.compareTo(value);
    }

    @Override
    public int hashCode() {
        return name.hashCode();
    }

    @Override
    protected Set<FunckyTypeVariable> getTypeVariables() {
        return Set.of();
    }

    @Override
    protected FunckySimpleType bind(final Map<FunckyTypeVariable, FunckyType> bindings) {
        return this;
    }
}
