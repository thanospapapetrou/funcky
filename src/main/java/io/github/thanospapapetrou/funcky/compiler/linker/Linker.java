package io.github.thanospapapetrou.funcky.compiler.linker;

import java.net.URI;
import java.net.URISyntaxException;

public class Linker {
    public static final String SCHEME_FUNCKY = "funcky"; // TODO language name
    public static final URI STDIN;

    static {
        try {
            STDIN = new URI(SCHEME_FUNCKY, "stdin", null);
        } catch (final URISyntaxException e) {
            throw new ExceptionInInitializerError(e);
        }
    }
}
