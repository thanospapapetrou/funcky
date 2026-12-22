package io.github.thanospapapetrou.funcky.compiler.tokenizer.exceptions;

import java.net.URI;

public final class UnrecognizedInputException extends TokenizerException {
    private static final String MESSAGE = "Unrecognized input `%1$s`";

    public UnrecognizedInputException(final String input, final URI file, final int line, final int column) {
        super(MESSAGE.formatted(input), file, line, column);
    }
}
