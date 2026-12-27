package io.github.thanospapapetrou.funcky.compiler.linker;

import java.net.URI;
import java.util.HashMap;
import java.util.Map;

import javax.script.ScriptContext;

import io.github.thanospapapetrou.funcky.FunckyFactory;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyType;

public record LinkedScript(Map<String, URI> imports, Map<String, FunckyExpression> definitions,
        Map<String, FunckyType> types) {

    public static LinkedScript getScript(final URI namespace) {
        return (LinkedScript) FunckyFactory.CONTEXT.getAttribute(namespace.toString(), ScriptContext.GLOBAL_SCOPE);
    }

    public static LinkedScript setScript(final URI namespace) {
        final LinkedScript script = new LinkedScript();
        FunckyFactory.CONTEXT.setAttribute(namespace.toString(), script, ScriptContext.GLOBAL_SCOPE);
        return script;
    }

    private LinkedScript() {
        this(new HashMap<>(), new HashMap<>(), new HashMap<>());
    }
}
