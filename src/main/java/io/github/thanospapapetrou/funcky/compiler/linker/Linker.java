package io.github.thanospapapetrou.funcky.compiler.linker;

import java.io.IOException;
import java.io.InputStream;
import java.net.MalformedURLException;
import java.net.URI;
import java.net.URISyntaxException;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.List;
import java.util.Locale;
import java.util.logging.Logger;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.FunckyFactory;
import io.github.thanospapapetrou.funcky.compiler.FunckyCompilationException;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyDefinition;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyImport;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyScript;
import io.github.thanospapapetrou.funcky.compiler.linker.exceptions.NameAlreadyDefinedException;
import io.github.thanospapapetrou.funcky.compiler.linker.exceptions.PrefixAlreadyBoundException;
import io.github.thanospapapetrou.funcky.runtime.FunckyValue;
import io.github.thanospapapetrou.funcky.runtime.prelude.HigherOrderFunction;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public class Linker {
    //    public static final Function<FunckyContext, FunckyFunctionType> MAIN_TYPE = FUNCTION(LIST(STRING), NUMBER);
    public static final String SCHEME_JAVA =
            System.getProperty("java.vm.specification.name").split(" ")[0].toLowerCase(Locale.ROOT);
    public static final URI STDIN;

    private static final Logger LOGGER = Logger.getLogger(Linker.class.getName());
    private static final String MESSAGE_END = "Linked `%1$s` in %2$d ms";
    private static final String MESSAGE_START = "Linking `%1$s`...";
    private static final String PRELUDE_SCRIPT = "/prelude/%1$s.%2$s";
    private static final String USER_DIR = "user.dir";
    private static final String TYPE = "%1$s\t%2$s";

    private final Clock clock;

    static {
        try {
            STDIN = new URI(getPreludeScheme(), "stdin", null);
        } catch (final URISyntaxException e) {
            throw new ExceptionInInitializerError(e);
        }
    }

    public static String getPreludeScheme() {
        return (String) FunckyFactory.CONTEXT.getAttribute(FunckyEngine.PARAMETER_SCHEME_PRELUDE,
                ScriptContext.GLOBAL_SCOPE);
    }

    public static InputStream getScript(final URI script) throws IOException {
        return script.getScheme().equals(getPreludeScheme())
                ? Linker.class.getResourceAsStream(PRELUDE_SCRIPT.formatted(script.getSchemeSpecificPart(),
                ((String[]) FunckyFactory.CONTEXT.getAttribute(FunckyEngine.PARAMETER_EXTENSIONS,
                        ScriptContext.GLOBAL_SCOPE))[0]))
                : script.toURL().openStream();

    }

    public static FunckyValue getNative(final URI namespace, final String name)
            throws ReflectiveOperationException {
        final Class<?> clazz = Class.forName(namespace.getSchemeSpecificPart());
        return (FunckyValue) clazz.getDeclaredField(name).get(clazz.getDeclaredConstructor().newInstance());
    }

    public Linker(final Clock clock) {
        this.clock = clock;
    }

    public FunckyExpression link(final FunckyExpression expression) throws FunckyCompilationException {
        LOGGER.fine(String.format(MESSAGE_START, Linker.STDIN));
        final Instant start = clock.instant();
        if (expression == null) {
            LOGGER.fine(String.format(MESSAGE_END, Linker.STDIN, Duration.between(start, clock.instant()).toMillis()));
            LOGGER.fine("");
            return null;
        }
        final LinkedScript linked = LinkedScript.setScript(STDIN);
        linked.definitions().put(FunckyScript.IT, expression);
        linked.types().put(FunckyScript.IT, new FunckyTypeVariable());
        final FunckyType type = expression.getType();
        linked.types().put(FunckyScript.IT, type);
        LOGGER.fine(type.toString());
        LOGGER.fine(String.format(MESSAGE_END, Linker.STDIN, Duration.between(start, clock.instant()).toMillis()));
        LOGGER.fine("");
        return expression;
    }

    public FunckyScript link(final FunckyScript script, final boolean main) throws FunckyCompilationException {
        LOGGER.fine(String.format(MESSAGE_START, script.getFile()));
        final Instant start = clock.instant();
        final LinkedScript linked = LinkedScript.setScript(script.getFile());
        for (final FunckyImport inport : script.getImports()) {
            if (linked.imports().containsKey(inport.prefix())) {
                throw new PrefixAlreadyBoundException(inport, script.getImports().stream()
                        .filter(imp -> imp.prefix().equals(inport.prefix()))
                        .findFirst().get());
            }
            linked.imports().put(inport.prefix(), inport.namespace());
        }
        for (final FunckyDefinition definition : script.getDefinitions()) {
            if (linked.definitions().containsKey(definition.name())) {
                throw new NameAlreadyDefinedException(definition, script.getDefinitions().stream()
                        .filter(def -> def.name().equals(definition.name()))
                        .findFirst().get());
            }
            linked.definitions().put(definition.name(), definition.expression());
        }
        for (final FunckyDefinition definition : script.getDefinitions()) {
            linked.types().put(definition.name(), new FunckyTypeVariable());
            final FunckyType type = definition.expression().getType();
            linked.types().put(definition.name(), type);
            LOGGER.fine(TYPE.formatted(definition.name(), type));
        }
        LOGGER.fine(String.format(MESSAGE_END, script.getFile(), Duration.between(start, clock.instant()).toMillis()));
        LOGGER.fine("");
        return script;
    }
}
