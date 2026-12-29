package io.github.thanospapapetrou.funcky;

import java.io.IOException;
import java.io.InputStream;
import java.util.List;
import java.util.Locale;
import java.util.Properties;
import java.util.logging.Logger;

import javax.script.ScriptContext;
import javax.script.ScriptEngineFactory;
import javax.script.SimpleBindings;
import javax.script.SimpleScriptContext;

public class FunckyFactory implements ScriptEngineFactory {
    public static final ScriptContext CONTEXT = new SimpleScriptContext();
    private static final String CONFIG_ENGINE = "Engine: %1$s %2$s";
    private static final String CONFIG_EXTENSIONS = "Extensions: %1$s";
    private static final String CONFIG_LANGUAGE = "Language: %1$s %2$s";
    private static final String CONFIG_MIME_TYPES = "MIME Types: %1$s";
    private static final String CONFIG_NAMES = "Names: %1$s";
    private static final String CONFIG_THREADING = "Threading: %1$s";
    private static final String DELIMITER_PARAMETER = ",";
    private static final String DELIMITER_SPECIFICATION = " ";
    private static final String DELIMITER_STATEMENT = "\n";
    private static final String JAVA_SPECIFICATION = "java.specification.name";
    private static final Logger LOGGER = Logger.getLogger(FunckyFactory.class.getName());
    private static final String PARAMETERS = "/funcky.properties";

    static {
        CONTEXT.setBindings(new SimpleBindings(), ScriptContext.GLOBAL_SCOPE);
        final Properties parameters = new Properties();
        try (final InputStream input = FunckyFactory.class.getResourceAsStream(PARAMETERS)) {
            parameters.load(input);
            for (final Object key : parameters.keySet()) {
                final String[] values = parameters.getProperty(key.toString()).split(DELIMITER_PARAMETER);
                CONTEXT.setAttribute(key.toString(), (values.length > 1) ? values : values[0],
                        ScriptContext.GLOBAL_SCOPE);
            }
            CONTEXT.setAttribute(FunckyEngine.PARAMETER_SCHEME_PRELUDE,
                    ((String) CONTEXT.getAttribute(FunckyEngine.LANGUAGE, ScriptContext.GLOBAL_SCOPE))
                            .toLowerCase(Locale.ROOT), ScriptContext.GLOBAL_SCOPE);
            CONTEXT.setAttribute(FunckyEngine.PARAMETER_SCHEME_NATIVE,
                    System.getProperty(JAVA_SPECIFICATION).split(DELIMITER_SPECIFICATION)[0].toLowerCase(Locale.ROOT),
                    ScriptContext.GLOBAL_SCOPE);
        } catch (final IOException e) {
            throw new ExceptionInInitializerError(e);
        }
    }

    public FunckyFactory() {
        LOGGER.config(CONFIG_LANGUAGE.formatted(getLanguageName(), getLanguageVersion()));
        LOGGER.config(CONFIG_ENGINE.formatted(getEngineName(), getEngineVersion()));
        LOGGER.config(CONFIG_NAMES.formatted(getNames()));
        LOGGER.config(CONFIG_MIME_TYPES.formatted(getMimeTypes()));
        LOGGER.config(CONFIG_EXTENSIONS.formatted(getExtensions()));
        LOGGER.config(CONFIG_THREADING.formatted(getParameter(FunckyEngine.PARAMETER_THREADING)));
    }

    @Override
    public String getLanguageName() {
        return getParameter(FunckyEngine.LANGUAGE);
    }

    @Override
    public String getLanguageVersion() {
        return getParameter(FunckyEngine.LANGUAGE_VERSION);
    }

    @Override
    public String getEngineName() {
        return getParameter(FunckyEngine.ENGINE);
    }

    @Override
    public String getEngineVersion() {
        return getParameter(FunckyEngine.ENGINE_VERSION);
    }

    @Override
    public List<String> getNames() {
        return getParameters(FunckyEngine.NAME);
    }

    @Override
    public List<String> getMimeTypes() {
        return getParameters(FunckyEngine.PARAMETER_MIME_TYPES);
    }

    @Override
    public List<String> getExtensions() {
        return getParameters(FunckyEngine.PARAMETER_EXTENSIONS);
    }


    @Override
    public String getParameter(final String key) {
        final List<String> parameters = getParameters(key);
        return ((parameters == null) || parameters.isEmpty()) ? null : parameters.getFirst();
    }

    @Override
    public String getMethodCallSyntax(final String object, final String method, final String... arguments) {
        // TODO
        throw new UnsupportedOperationException();
    }

    @Override
    public String getOutputStatement(final String toDisplay) {
        // TODO
        return "";
    }

    @Override
    public String getProgram(final String... statements) {
        return String.join(DELIMITER_STATEMENT, statements);
    }

    @Override
    public FunckyEngine getScriptEngine() {
        return new FunckyEngine(this);
    }

    private List<String> getParameters(final String key) {
        final Object parameters = CONTEXT.getAttribute(key, ScriptContext.GLOBAL_SCOPE);
        if (parameters instanceof String string) {
            return List.of(string);
        } else if (parameters instanceof String[] strings) {
            return List.of(strings);
        } else if (parameters instanceof Object object) {
            return List.of(object.toString());
        }
        return null;
    }
}
