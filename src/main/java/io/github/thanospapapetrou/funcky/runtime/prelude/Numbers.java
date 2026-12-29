package io.github.thanospapapetrou.funcky.runtime.prelude;

import java.math.BigDecimal;
import java.math.RoundingMode;
import java.util.List;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.FunckyNumber;
import io.github.thanospapapetrou.funcky.runtime.types.FunckySimpleType;

public final class Numbers extends FunckyLibrary {
    private static final String ERROR_DIVISION_BY_ZERO = "Division by zero";
    private static final String ERROR_INSUFFICIENT_SCALE = "Insufficient scale `%1$s` for rounding mode `%2$s`";
    private static final String ERROR_INVALID_SCALE = "Invalid scale `%1$s`, should be an int";
    private static final String ERROR_INVALID_ROUNDING_MODE = "Invalid rounding mode `%1$s`";

    public final HigherOrderFunction plus = new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
        @Override
        public FunckyNumber apply(final List<FunckyExpression> arguments) {
            return (FunckyNumber) arguments.getFirst().eval((ScriptContext) null);
        }
    };
    public final HigherOrderFunction minus = new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
        @Override
        public FunckyNumber apply(final List<FunckyExpression> arguments) {
            return new FunckyNumber(((FunckyNumber) arguments.getFirst().eval((ScriptContext) null)).getValue().negate());
        }
    };
    public final HigherOrderFunction add =
            new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
                @Override
                public FunckyNumber apply(final List<FunckyExpression> arguments) {
                    return new FunckyNumber(((FunckyNumber) arguments.get(0).eval((ScriptContext) null)).getValue()
                            .add(((FunckyNumber) arguments.get(1).eval((ScriptContext) null)).getValue()));
                }
            };
    public final HigherOrderFunction subtract =
            new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
                @Override
                public FunckyNumber apply(final List<FunckyExpression> arguments) {
                    return new FunckyNumber(((FunckyNumber) arguments.get(0).eval((ScriptContext) null)).getValue()
                            .subtract(((FunckyNumber) arguments.get(1).eval((ScriptContext) null)).getValue()));
                }
            };
    public final HigherOrderFunction multiply =
            new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
                @Override
                public FunckyNumber apply(final List<FunckyExpression> arguments) {
                    return new FunckyNumber(((FunckyNumber) arguments.get(0).eval((ScriptContext) null)).getValue()
                            .multiply(((FunckyNumber) arguments.get(1).eval((ScriptContext) null)).getValue()));
                }
            };
    public final HigherOrderFunction divide =
            new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER, FunckySimpleType.NUMBER,
                    FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
                @Override
                public FunckyNumber apply(final List<FunckyExpression> arguments) {
                    final BigDecimal divisor = ((FunckyNumber) arguments.get(1).eval((ScriptContext) null)).getValue();
                    if (divisor.compareTo(BigDecimal.ZERO) == 0) {
                        throw new RuntimeException(ERROR_DIVISION_BY_ZERO); // TODO
                    }
                    final FunckyNumber scale = (FunckyNumber) arguments.get(2).eval((ScriptContext) null);
                    final FunckyNumber roundingMode = (FunckyNumber) arguments.get(3).eval((ScriptContext) null);
                    try {
                        return new FunckyNumber(
                                ((FunckyNumber) arguments.getFirst().eval((ScriptContext) null)).getValue()
                                        .divide(divisor, requireInt(scale, String.format(ERROR_INVALID_SCALE, scale)),
                                                requireEnum(roundingMode, RoundingMode.class,
                                                        String.format(ERROR_INVALID_ROUNDING_MODE, roundingMode))));
                    } catch (final ArithmeticException e) {
                        throw new RuntimeException(String.format(ERROR_INSUFFICIENT_SCALE, scale, roundingMode)); // TODO
                    }
                }
            };
    public final HigherOrderFunction _byte = new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
        @Override
        public FunckyNumber apply(final List<FunckyExpression> arguments) {
            return new FunckyNumber(new BigDecimal(((FunckyNumber) arguments.getFirst().eval((ScriptContext) null))
                    .getValue().byteValue()));
        }
    };
    public final HigherOrderFunction _short =
            new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
                @Override
                public FunckyNumber apply(final List<FunckyExpression> arguments) {
                    return new FunckyNumber(
                            new BigDecimal(((FunckyNumber) arguments.getFirst().eval((ScriptContext) null))
                                    .getValue().shortValue()));
                }
            };
    public final HigherOrderFunction _int = new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
        @Override
        public FunckyNumber apply(final List<FunckyExpression> arguments) {
            return new FunckyNumber(new BigDecimal(((FunckyNumber) arguments.getFirst().eval((ScriptContext) null))
                    .getValue().intValue()));
        }
    };
    public final HigherOrderFunction _long = new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
        @Override
        public FunckyNumber apply(final List<FunckyExpression> arguments) {
            return new FunckyNumber(new BigDecimal(((FunckyNumber) arguments.getFirst().eval((ScriptContext) null))
                    .getValue().longValue()));
        }
    };
    public final HigherOrderFunction _float =
            new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
                @Override
                public FunckyNumber apply(final List<FunckyExpression> arguments) {
                    return new FunckyNumber(
                            new BigDecimal(((FunckyNumber) arguments.getFirst().eval((ScriptContext) null))
                                    .getValue().floatValue()));
                }
            };
    public final HigherOrderFunction _double =
            new HigherOrderFunction(FunckySimpleType.NUMBER, FunckySimpleType.NUMBER) {
                @Override
                public FunckyNumber apply(final List<FunckyExpression> arguments) {
                    return new FunckyNumber(
                            new BigDecimal(((FunckyNumber) arguments.getFirst().eval((ScriptContext) null))
                                    .getValue().doubleValue()));
                }
            };
}
