package io.github.thanospapapetrou.funcky.runtime;

import io.github.thanospapapetrou.funcky.runtime.types.FunckySimpleType;

public final class FunckyCharacter extends FunckyValue<FunckyCharacter> {
    private final char value;

    public FunckyCharacter(final char value) {
        this.value = value;
    }

    @Override
    public FunckySimpleType<FunckyCharacter> getType() {
        return FunckySimpleType.CHARACTER;
    }

    @Override
    public int compareTo(final FunckyValue<?> value) {
        return (value instanceof FunckyCharacter character) ? Character.compare(this.value, character.value) : super.compareTo(value);
    }

    @Override
    public int hashCode() {
        return Character.hashCode(value);
    }

    @Override
    public String toString() {
        return Character.toString(value);
    }
}
