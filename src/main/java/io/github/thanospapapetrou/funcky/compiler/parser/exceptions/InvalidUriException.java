package io.github.thanospapapetrou.funcky.compiler.parser.exceptions;

import io.github.thanospapapetrou.funcky.compiler.tokenizer.Token;

public final class InvalidUriException extends ParserException {
    private static final String MESSAGE = "Invalid URI `%1$s`";

    public InvalidUriException(final Token token) {
        super(MESSAGE.formatted(token.stringValue()), token); // TODO does this also need the URI syntax exception?
    }
}