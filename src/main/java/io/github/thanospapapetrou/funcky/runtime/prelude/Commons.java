package io.github.thanospapapetrou.funcky.runtime.prelude;

import java.math.BigDecimal;
import java.util.List;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.FunckyBoolean;
import io.github.thanospapapetrou.funcky.runtime.FunckyList;
import io.github.thanospapapetrou.funcky.runtime.FunckyNumber;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyListType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckySimpleType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public final class Commons extends FunckyLibrary {
    private static final String ERROR_INVALID_NUMBER ="Invalid number `%1$s`";

    private final FunckyTypeVariable a = new FunckyTypeVariable();
    private final FunckyTypeVariable b = new FunckyTypeVariable();
    //    private final FunckyLiteral nil = new FunckyLiteral(new FunckyRecord()); // TODO
    public final HigherOrderFunction equal = new HigherOrderFunction(a, a, FunckySimpleType.BOOLEAN) {
        @Override
        public FunckyBoolean apply(final List<FunckyExpression> arguments) {
            return arguments.get(0).eval((ScriptContext) null).equals(arguments.get(1).eval((ScriptContext) null))
                    ? FunckyBoolean.TRUE : FunckyBoolean.FALSE;
        }
    };
    public final HigherOrderFunction compare = new HigherOrderFunction(a, a, FunckySimpleType.NUMBER) {
        @Override
        public FunckyNumber apply(final List<FunckyExpression> arguments) {
            return new FunckyNumber(new BigDecimal(Integer.compare(arguments.get(0).eval((ScriptContext) null)
                    .compareTo(arguments.get(1).eval((ScriptContext) null)), 0)));
        }
    };
    public final HigherOrderFunction hash = new HigherOrderFunction(a, FunckySimpleType.NUMBER) {
        @Override
        public FunckyNumber apply(final List<FunckyExpression> arguments) {
            return new FunckyNumber(new BigDecimal(arguments.getFirst().eval((ScriptContext) null).hashCode()));
        }
    };
    public final HigherOrderFunction _if = new HigherOrderFunction(FunckySimpleType.BOOLEAN, a, a, a) {
        @Override
        public FunckyValue apply(final List<FunckyExpression> arguments) {
            return (((FunckyBoolean) arguments.get(0).eval((ScriptContext) null)).getValue()
                    ? arguments.get(1) : arguments.get(2)).eval((ScriptContext) null);
        }
    };
//    public final HigherOrderFunction string = new HigherOrderFunction(a, FunckyListType.STRING) { // TODO
//        @Override
//        public FunckyValue apply(final List<FunckyExpression> arguments) {
//            return (ScriptContext) null.getEngine()
//                    .toFuncky(arguments.getFirst().eval((ScriptContext) null).toString());
//        }
//    };
    public final HigherOrderFunction number = new HigherOrderFunction(FunckyListType.STRING, FunckySimpleType.NUMBER) {
        @Override
        public FunckyNumber apply(final List<FunckyExpression> arguments) {
            final FunckyList value = (FunckyList) arguments.getFirst().eval((ScriptContext) null);
            try {
                return new FunckyNumber(new BigDecimal(value.toString()));
            } catch (final NumberFormatException e) {
                throw new RuntimeException(String.format(ERROR_INVALID_NUMBER, value)); // TODO
            }
        }
    };
    // TODO
    //    public final HigherOrderFunction exit = new HigherOrderFunction(FunckySimpleType.NUMBER, IO(UNIT)) {
    //        @Override
    //        public FunckyMonad apply(final List<FunckyExpression> arguments) {
    //            java.lang.System.exit(((FunckyNumber) arguments.getFirst().eval((ScriptContext) null)).getValue().intValue());
    //            return new FunckyMonad(IO(UNIT), () -> nil);
    //        }
    //    };
    public final HigherOrderFunction error = new HigherOrderFunction(FunckyListType.STRING, a) {
        @Override
        public FunckyValue apply(final List<FunckyExpression> arguments) {
            throw new RuntimeException(arguments.getFirst().eval((ScriptContext) null).toString()); // TODO
        }
    };
    public final HigherOrderFunction bottom = new HigherOrderFunction(a, b) {
        @Override
        public FunckyValue apply(final List<FunckyExpression> arguments) {
            return apply(arguments.getFirst());
        }
    };
}
