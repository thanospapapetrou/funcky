package io.github.thanospapapetrou.funcky;

import java.io.IOException;
import java.io.InputStream;
import java.util.List;
import java.util.Properties;

import javax.script.ScriptContext;
import javax.script.ScriptEngineFactory;
import javax.script.SimpleBindings;
import javax.script.SimpleScriptContext;

public class FunckyFactory implements ScriptEngineFactory {
    private static final ScriptContext CONTEXT = new SimpleScriptContext();
    private static final String DELIMITER_PARAMETER = ",";
    private static final String DELIMITER_STATEMENT = "\n";
    private static final String PARAMETERS = "/funcky.properties";

    static {
        CONTEXT.setBindings(new SimpleBindings(), ScriptContext.GLOBAL_SCOPE);
        final Properties parameters = new Properties();
        try (final InputStream input = FunckyFactory.class.getResourceAsStream(PARAMETERS)) {
            parameters.load(input);
            for (final Object key : parameters.keySet()) {
                CONTEXT.setAttribute(key.toString(), parameters.getProperty(key.toString()).split(DELIMITER_PARAMETER),
                        ScriptContext.GLOBAL_SCOPE);
            }
        } catch (final IOException e) {
            throw new ExceptionInInitializerError(e);
        }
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
        return parameters.isEmpty() ? null : parameters.getFirst();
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
        final String[] parameters = (String[]) CONTEXT.getAttribute(key, ScriptContext.GLOBAL_SCOPE);
        return (parameters == null) ? List.of() : List.of(parameters);
    }
}
