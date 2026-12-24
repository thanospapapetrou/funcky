package io.github.thanospapapetrou.funcky;

import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.io.InputStreamReader;
import java.net.URISyntaxException;
import java.util.Arrays;
import java.util.Map;
import java.util.Optional;
import java.util.logging.ConsoleHandler;
import java.util.logging.Level;
import java.util.logging.Logger;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.compiler.FunckyCompilationException;
import io.github.thanospapapetrou.funcky.compiler.linker.Linker;
import io.github.thanospapapetrou.funcky.compiler.parser.Parser;
import io.github.thanospapapetrou.funcky.compiler.tokenizer.Tokenizer;
import io.github.thanospapapetrou.funcky.logging.FunckyLogFormatter;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;

public class Funcky {
    private static final String ERROR_READING = "Error reading %1$s";
    private static final Logger LOGGER = Logger.getLogger(Funcky.class.getName());
    private static final String PROMPT = "%n%1$s> ";

    private final FunckyEngine engine;

    public static void main(final String[] arguments) {
        final Funcky funcky = new Funcky(arguments.length == 0);
        if (arguments.length == 0) {
            funcky.readEvalPrintLoop();
        } else {
            funcky.runScript(arguments[0], Arrays.copyOfRange(arguments, 1, arguments.length));
        }
    }

    public Funcky(final boolean logging) {
        this(new FunckyFactory().getScriptEngine());
        if (logging) {
            Map.of(
                    Tokenizer.class, Level.FINEST,
                    Parser.class, Level.FINER,
                    Linker.class, Level.FINE,
                    FunckyEngine.class, Level.INFO,
                    FunckyFactory.class, Level.CONFIG,
                    Funcky.class, Level.WARNING
            ).forEach((clazz, level) -> {
                final Logger logger = Logger.getLogger(clazz.getName());
                logger.setLevel(level);
                logger.setUseParentHandlers(false);
                final ConsoleHandler handler = new ConsoleHandler();
                handler.setLevel(level);
                handler.setFormatter(new FunckyLogFormatter());
                logger.addHandler(handler);
            });
        }
    }

    private Funcky(final FunckyEngine engine) {
        this.engine = engine;
    }

    private void readEvalPrintLoop() {
        final String prompt = PROMPT.formatted(engine.getFactory().getLanguageName());
        try (final BufferedReader reader = new BufferedReader(new InputStreamReader(System.in))) {
            String expression;
            System.out.print(prompt);
            while ((expression = reader.readLine()) != null) {
                try {
                    Optional.ofNullable(engine.eval(expression, engine.getContext()))
                            .map(FunckyValue::toString)
                            .ifPresent(System.out::println);
                } catch (final FunckyCompilationException e) {
                    LOGGER.log(Level.WARNING, e.getMessage(), e);
                }
                System.out.print(prompt);
            }
        } catch (final IOException e) {
            LOGGER.log(Level.SEVERE, ERROR_READING.formatted(Linker.STDIN), e);
        }
    }

    private void runScript(final String script, final String... arguments) {
        try (final InputStreamReader reader = new InputStreamReader(new File(script).toURI().toURL().openStream())) {
            engine.getContext().setAttribute(FunckyEngine.FILENAME, script, ScriptContext.ENGINE_SCOPE);
            engine.getContext().setAttribute(FunckyEngine.ARGV, arguments, ScriptContext.ENGINE_SCOPE);
            System.exit(engine.eval(reader, engine.getContext()).getValue().intValue());
        } catch (final FunckyCompilationException e) {
            LOGGER.log(Level.WARNING, e.getMessage(), e);
        } catch (final IOException e) {
            LOGGER.log(Level.SEVERE, String.format(ERROR_READING, script), e);
        }
    }
}
