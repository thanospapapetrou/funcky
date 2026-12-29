package io.github.thanospapapetrou.funcky.runtime.prelude;

import java.util.List;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.FunckyCompilationException;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.FunckyBoolean;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyFunctionType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyListType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckySimpleType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public final class Types extends FunckyLibrary {
    private static final String ERROR_BASE = "Can not get base of non-monad type `%1$s`";
    private static final String ERROR_COMPONENTS = "Can not get components of non-record type `%1$s`";
    private static final String ERROR_DOMAIN = "Can not get domain of non-function type `%1$s`";
    private static final String ERROR_ELEMENT = "Can not get element of non-list type `%1$s`";
    private static final String ERROR_RANGE = "Can not get range of non-function type `%1$s`";
    private static final String ERROR_UNIFY = "Can not unify `%1$s` with `%2$s`";

    public final FunckySimpleType Type = FunckySimpleType.TYPE;
    public final FunckySimpleType Boolean = FunckySimpleType.BOOLEAN;
    public final FunckySimpleType Number = FunckySimpleType.NUMBER;
    public final FunckySimpleType Character = FunckySimpleType.CHARACTER;
    public final HigherOrderFunction Function = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE,
            FunckySimpleType.TYPE) {
        @Override
        public FunckyFunctionType apply(final List<FunckyExpression> arguments) {
            return new FunckyFunctionType(arguments.get(0), arguments.get(1));
        }
    };
    public final HigherOrderFunction domain = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
        @Override
        public FunckyType apply(final List<FunckyExpression> arguments) {
            final FunckyType type = (FunckyType) arguments.getFirst().eval((ScriptContext) null);
            if (type instanceof FunckyFunctionType function) {
                return (FunckyType) function.getDomain().eval((ScriptContext) null);
            }
            throw new RuntimeException(String.format(ERROR_DOMAIN, type)); // TODO
        }
    };
    public final HigherOrderFunction range = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
        @Override
        public FunckyType apply(final List<FunckyExpression> arguments) {
            final FunckyType type = (FunckyType) arguments.getFirst().eval((ScriptContext) null);
            if (type instanceof FunckyFunctionType function) {
                return (FunckyType) function.getRange().eval((ScriptContext) null);
            }
            throw new RuntimeException(String.format(ERROR_RANGE, type)); // TODO
        }
    };
    public final HigherOrderFunction List = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
        @Override
        public FunckyListType apply(final List<FunckyExpression> arguments) {
            return new FunckyListType(arguments.getFirst());
        }
    };
    public final HigherOrderFunction element = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
        @Override
        public FunckyType apply(final List<FunckyExpression> arguments) {
            final FunckyType type = (FunckyType) arguments.getFirst().eval((ScriptContext) null);
            if (type instanceof FunckyListType list) {
                return (FunckyType) list.getElement().eval((ScriptContext) null);
            }
            throw new RuntimeException(String.format(ERROR_ELEMENT, type)); // TODO
        }
    };
    // TODO
    //    public final HigherOrderFunction Record = new HigherOrderFunction(LIST(FunckySimpleType.TYPE), FunckySimpleType.TYPE) {
    //        @Override
    //        public FunckyRecordType apply(final List<FunckyExpression> arguments) {
    //            return new FunckyRecordType(arguments.getFirst());
    //        }
    //    };
    //    public final HigherOrderFunction components = new HigherOrderFunction(FunckySimpleType.TYPE, LIST(FunckySimpleType.TYPE)) {
    //        @Override
    //        public FunckyList apply(final List<FunckyExpression> arguments) {
    //            final FunckyType type = (FunckyType) arguments.getFirst().eval((ScriptContext) null);
    //            if (type instanceof FunckyRecordType record) {
    //                return (FunckyList) record.getComponents().eval((ScriptContext) null);
    //            }
    //            throw new RuntimeException(String.format(ERROR_COMPONENTS, type)); // TODO
    //        }
    //    };
    //    public final HigherOrderFunction Maybe = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
    //        @Override
    //        public FunckyMonadicType apply(final List<FunckyExpression> arguments) {
    //            return new FunckyMonadicType(FunckyMonadicType.MAYBE, arguments.getFirst());
    //        }
    //    };
    //    public final HigherOrderFunction IO = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
    //        @Override
    //        public FunckyMonadicType apply(final List<FunckyExpression> arguments) {
    //            return new FunckyMonadicType(FunckyMonadicType.IO, arguments.getFirst());
    //        }
    //    };
    //    public final HigherOrderFunction base = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
    //        @Override
    //        public FunckyType apply(final List<FunckyExpression> arguments) {
    //            final FunckyType type = (FunckyType) arguments.getFirst().eval((ScriptContext) null);
    //            if (type instanceof FunckyMonadicType monad) {
    //                return (FunckyType) monad.getBase().eval((ScriptContext) null);
    //            }
    //            throw new RuntimeException(String.format(ERROR_BASE, type)); // TODO
    //        }
    //    };
    public HigherOrderFunction type = new HigherOrderFunction(new FunckyTypeVariable(), FunckySimpleType.TYPE) {
        @Override
        public FunckyType apply(final List<FunckyExpression> arguments) {
            try {
                return arguments.getFirst().getType();
            } catch (final FunckyCompilationException e) {
                throw new RuntimeException(e); // TODO
            }
        }
    };
    public final HigherOrderFunction typeVariable = new HigherOrderFunction(FunckySimpleType.TYPE,
            FunckySimpleType.BOOLEAN) {
        @Override
        public FunckyBoolean apply(final List<FunckyExpression> arguments) {
            return (arguments.getFirst().eval((ScriptContext) null) instanceof FunckyTypeVariable) ? FunckyBoolean.TRUE
                    : FunckyBoolean.FALSE;
        }
    };
    public final HigherOrderFunction functionType =
            new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.BOOLEAN) {
                @Override
                public FunckyBoolean apply(final List<FunckyExpression> arguments) {
                    return (arguments.getFirst().eval((ScriptContext) null) instanceof FunckyFunctionType)
                            ? FunckyBoolean.TRUE : FunckyBoolean.FALSE;
                }
            };
    public final HigherOrderFunction listType =
            new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.BOOLEAN) {
                @Override
                public FunckyBoolean apply(final List<FunckyExpression> arguments) {
                    return (arguments.getFirst().eval((ScriptContext) null) instanceof FunckyListType)
                            ? FunckyBoolean.TRUE : FunckyBoolean.FALSE;
                }
            };
//    public final HigherOrderFunction recordType =
//            new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.BOOLEAN) {
//                @Override
//                public FunckyBoolean apply(final List<FunckyExpression> arguments) {
//                    return (arguments.getFirst().eval((ScriptContext) null) instanceof FunckyRecordType)
//                            ? FunckyBoolean.TRUE : FunckyBoolean.FALSE;
//                }
//            }; TODO
    public final HigherOrderFunction free = new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
        @Override
        public FunckyType apply(final List<FunckyExpression> arguments) {
            return ((FunckyType) arguments.getFirst().eval((ScriptContext) null)).free();
        }
    };
    public final HigherOrderFunction unify =
            new HigherOrderFunction(FunckySimpleType.TYPE, FunckySimpleType.TYPE, FunckySimpleType.TYPE) {
                @Override
                public FunckyType apply(final List<FunckyExpression> arguments) {
                    final FunckyType type = (FunckyType) arguments.get(0).eval((ScriptContext) null);
                    final FunckyType otherType = (FunckyType) arguments.get(1).eval((ScriptContext) null);
                    final FunckyType result = type.unify(otherType);
                    if (result == null) {
                        throw new RuntimeException(String.format(ERROR_UNIFY, type, otherType)); // TODO
                    }
                    return result;
                }
            };
}
