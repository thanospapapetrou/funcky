package io.github.thanospapapetrou.funcky;

import java.io.File;
import java.io.IOException;
import java.io.InputStreamReader;
import java.io.Reader;
import java.net.URI;
import java.nio.charset.StandardCharsets;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayDeque;
import java.util.logging.Logger;
import java.util.stream.Collectors;

import javax.script.AbstractScriptEngine;
import javax.script.Compilable;
import javax.script.Invocable;
import javax.script.ScriptContext;
import javax.script.ScriptException;
import javax.script.SimpleBindings;

import io.github.thanospapapetrou.funcky.compiler.FunckyCompilationException;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyScript;
import io.github.thanospapapetrou.funcky.compiler.linker.Linker;
import io.github.thanospapapetrou.funcky.compiler.parser.Parser;
import io.github.thanospapapetrou.funcky.compiler.preprocessor.Preprocessor;
import io.github.thanospapapetrou.funcky.compiler.tokenizer.TokenType;
import io.github.thanospapapetrou.funcky.compiler.tokenizer.Tokenizer;
import io.github.thanospapapetrou.funcky.runtime.FunckyNumber;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;

public class FunckyEngine extends AbstractScriptEngine implements Compilable, Invocable {
    public static final String PARAMETER_EXTENSIONS = "io.github.thanospapapetrou.funcky.extensions";
    public static final String PARAMETER_MIME_TYPES = "io.github.thanospapapetrou.funcky.mime_types";
    public static final String PARAMETER_SCHEME_NATIVE = "io.github.thanospapapetrou.funcky.scheme.native";
    public static final String PARAMETER_SCHEME_PRELUDE = "io.github.thanospapapetrou.funcky.scheme.prelude";
    public static final String PARAMETER_THREADING = "THREADING";
    private static final Logger LOGGER = Logger.getLogger(FunckyEngine.class.getName());
    private static final String MESSAGE_COMPILATION = "Compilation finished in %1$d ms";

    private final FunckyFactory factory;
    private final Linker linker;
    private final Preprocessor preprocessor;
    private final Parser parser;
    private final Tokenizer tokenizer;
    private final Clock clock;

    FunckyEngine(final FunckyFactory factory) {
        this(factory, Clock.systemUTC());
    }

    private FunckyEngine(final FunckyFactory factory, final Clock clock) {
        this.factory = factory;
        this.linker = new Linker(clock);
        this.preprocessor = new Preprocessor(this);
        this.parser = new Parser(this, clock);
        this.tokenizer = new Tokenizer(clock);
        this.clock = clock;
    }

    @Override
    public FunckyFactory getFactory() {
        return factory;
    }

    @Override
    public SimpleBindings createBindings() {
        return new SimpleBindings();
    }

    public FunckyScript compile(final URI script) throws FunckyCompilationException {
        try (final InputStreamReader input = new InputStreamReader(Linker.getScript(script),
                StandardCharsets.UTF_8)) { // TODO encoding
            return compile(input, script, false);
        } catch (final IOException e) {
            throw new FunckyCompilationException(e);
        }
    }

    @Override
    public FunckyExpression compile(final String expression) throws FunckyCompilationException {
        final Instant start = clock.instant();
        final FunckyExpression expr =
                linker.link(preprocessor.preprocess(parser.parse(tokenizer.tokenize(expression).stream()
                        .filter(token -> token.type() != TokenType.COMMENT)
                        .collect(Collectors.toCollection(ArrayDeque::new)))));
        LOGGER.info(MESSAGE_COMPILATION.formatted(Duration.between(start, clock.instant()).toMillis()));
        return expr;
    }

    @Override
    public FunckyScript compile(final Reader script) throws FunckyCompilationException {
        try {
            return compile(script, new File((String) getContext().getAttribute(FILENAME, ScriptContext.ENGINE_SCOPE))
                    .getCanonicalFile().toURI(), true);
        } catch (final IOException e) {
            throw new FunckyCompilationException(e);
        }
    }

    private FunckyScript compile(final Reader script, final URI file, final boolean main)
            throws FunckyCompilationException {
        final Instant start = clock.instant();
        final FunckyScript scr =
                linker.link(preprocessor.preprocess(parser.parse(tokenizer.tokenize(script, file).stream()
                        .filter(token -> token.type() != TokenType.COMMENT)
                        .collect(Collectors.toCollection(ArrayDeque::new)), file)), main);
        LOGGER.info(MESSAGE_COMPILATION.formatted(Duration.between(start, clock.instant()).toMillis()));
        return scr;
    }

    @Override
    public FunckyValue eval(final String expression, final ScriptContext context) throws FunckyCompilationException {
        final FunckyExpression expr = compile(expression);
        return (expr == null) ? null : expr.eval(context);
    }

    @Override
    public FunckyNumber eval(final Reader script, final ScriptContext context) throws FunckyCompilationException {
        return compile(script).eval(context);
    }

    @Override
    public Object invokeMethod(final Object object, final String method, final Object... arguments)
            throws ScriptException, NoSuchMethodException {
        return null; // TODO
    }

    @Override
    public Object invokeFunction(final String function, final Object... arguments)
            throws ScriptException, NoSuchMethodException {
        return null; // TODO
    }

    @Override
    public <T> T getInterface(final Class<T> clazz) {
        return null; // TODO
    }

    @Override
    public <T> T getInterface(final Object object, final Class<T> clazz) {
        return null; // TODO
    }
}
