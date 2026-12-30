package io.github.thanospapapetrou.funcky.compiler.parser;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.net.URI;
import java.net.URISyntaxException;
import java.time.Clock;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.HashSet;
import java.util.List;
import java.util.Objects;
import java.util.Queue;
import java.util.Set;
import java.util.TreeSet;
import java.util.logging.Logger;

import io.github.thanospapapetrou.funcky.FunckyEngine;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyApplication;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyDefinition;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpandedReference;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyExpression;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyImport;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLiteral;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyLocalReference;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyQualifiedReference;
import io.github.thanospapapetrou.funcky.compiler.ast.FunckyScript;
import io.github.thanospapapetrou.funcky.compiler.linker.Linker;
import io.github.thanospapapetrou.funcky.compiler.parser.exceptions.InvalidUriException;
import io.github.thanospapapetrou.funcky.compiler.parser.exceptions.ParserException;
import io.github.thanospapapetrou.funcky.compiler.parser.exceptions.UnexpectedTokenException;
import io.github.thanospapapetrou.funcky.compiler.tokenizer.Token;
import io.github.thanospapapetrou.funcky.compiler.tokenizer.TokenType;
import io.github.thanospapapetrou.funcky.runtime.FunckyCharacter;
import io.github.thanospapapetrou.funcky.runtime.FunckyList;
import io.github.thanospapapetrou.funcky.runtime.FunckyNumber;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyListType;
import io.github.thanospapapetrou.funcky.runtime.types.FunckyTypeVariable;

public class Parser {
    private static final Set<TokenType> FIRST = Set.of(
            TokenType.BINARY_NUMBER,
            TokenType.OCTAL_NUMBER,
            TokenType.DECIMAL_NUMBER,
            TokenType.HEXADECIMAL_NUMBER,
            TokenType.CHARACTER,
            TokenType.OCTAL_CHARACTER,
            TokenType.HEXADECIMAL_CHARACTER,
            TokenType.STRING,
            TokenType.SYMBOL,
            TokenType.LEFT_PARENTHESIS,
            TokenType.LEFT_SQUARE_BRACKET,
            TokenType.LEFT_CURLY_BRACKET
    );
    private static final String INDENTATION_CONTINUE = "│ ";
    private static final String INDENTATION_EMPTY = "  ";
    private static final String INDENTATION_INTERMEDIATE = "├ ";
    private static final String INDENTATION_FINAL = "└ ";
    private static final String LOG_DEFINITION = "Definition `%1$s` %2$s %3$d 1";
    private static final String LOG_EXPRESSION = "%1$s `%2$s` %3$s %4$d %5$d";
    private static final String LOG_IMPORT = "Import `%1$s` %2$s %3$d 1";
    private static final String LOG_SCRIPT = "Script %1$s 1 1";
    private static final Logger LOGGER = Logger.getLogger(Parser.class.getName());
    private static final String MESSAGE_END = "Parsed `%1$s` in %2$d ms";
    private static final String MESSAGE_START = "Parsing `%1$s`...";
    private static final String TYPE_VARIABLE = "$_";
    private static final String UNEXPECTED_TOKEN = "Unexpected token `%1$s`";

    private final FunckyEngine engine;
    private final Clock clock;

    private static Set<TokenType> union(final Set<TokenType> a, final Set<TokenType> b) {
        final Set<TokenType> result = new HashSet<>();
        result.addAll(a);
        result.addAll(b);
        return result;
    }


    public Parser(final FunckyEngine engine, final Clock clock) {
        this.engine = engine;
        this.clock = clock;
    }

    public FunckyExpression parse(final Queue<Token> input) throws ParserException {
        LOGGER.finer(MESSAGE_START.formatted(Linker.STDIN));
        final Instant start = clock.instant();
        final FunckyExpression expression =
                (peek(input, union(FIRST, Set.of(TokenType.EOL))).type() == TokenType.EOL)
                        ? null : parseComplexExpression(input, Set.of(TokenType.EOL));
        consume(input, TokenType.EOL);
        consume(input, TokenType.EOF);
        log(expression)
                .forEach(LOGGER::finer);
        LOGGER.finer(MESSAGE_END.formatted(Linker.STDIN, Duration.between(start, clock.instant()).toMillis()));
        LOGGER.finer("");
        return expression;
    }

    public FunckyScript parse(final Queue<Token> input, final URI file) throws ParserException {
        LOGGER.finer(MESSAGE_START.formatted(file));
        final Instant start = clock.instant();
        final FunckyScript script = new FunckyScript(engine, file);
        while (true) {
            final Token token = consume(input, Set.of(TokenType.SYMBOL, TokenType.EOL, TokenType.EOF));
            switch (token.type()) {
                case SYMBOL:
                    if (consume(input, Set.of(TokenType.COLON, TokenType.SPACE)).type() == TokenType.COLON) {
                        consume(input, TokenType.SPACE);
                        final URI namespace = parseUri(consume(input, TokenType.STRING));
                        consume(input, TokenType.EOL);
                        script.getImports().add(new FunckyImport(token.file(), token.line(), token.value(), namespace));
                    } else {
                        consume(input, TokenType.EQUAL);
                        consume(input, TokenType.SPACE);
                        final FunckyExpression expression = parseComplexExpression(input, Set.of(TokenType.EOL));
                        consume(input, TokenType.EOL);
                        script.getDefinitions().add(new FunckyDefinition(token.file(), token.line(), token.value(),
                                expression));
                    }
                    break;
                case EOL:
                    break;
                case EOF:
                    log(script)
                            .forEach(LOGGER::finer);
                    LOGGER.finer(MESSAGE_END.formatted(file, Duration.between(start, clock.instant()).toMillis()));
                    LOGGER.finer("");
                    return script;
            }
        }
    }

    private FunckyExpression parseComplexExpression(final Queue<Token> input,
            final Set<TokenType> follow) throws ParserException {
        FunckyExpression expression = parseSimpleExpression(input, follow);
        while (true) {
            if (peek(input, union(Set.of(TokenType.SPACE), follow)).type() == TokenType.SPACE) {
                consume(input, TokenType.SPACE);
                expression = new FunckyApplication(expression, parseSimpleExpression(input, follow));
            } else {
                return expression;
            }
        }
    }

    private FunckyExpression parseSimpleExpression(final Queue<Token> input,
            final Set<TokenType> follow) throws ParserException {
        final Token token = consume(input, FIRST);
        switch (token.type()) {
            case BINARY_NUMBER:
            case OCTAL_NUMBER:
            case HEXADECIMAL_NUMBER:
                return new FunckyLiteral(engine, token.file(), token.line(), token.column(),
                        new FunckyNumber(new BigDecimal(new BigInteger(token.signedValue(),
                                token.type().getRadix().getRadix()))));
            case DECIMAL_NUMBER:
                return new FunckyLiteral(engine, token.file(), token.line(), token.column(),
                        new FunckyNumber(new BigDecimal(token.value())));
            case CHARACTER:
                return new FunckyLiteral(engine, token.file(), token.line(), token.column(),
                        new FunckyCharacter(token.stringValue().charAt(0)));
            case OCTAL_CHARACTER:
            case HEXADECIMAL_CHARACTER:
                return new FunckyLiteral(engine, token.file(), token.line(), token.column(),
                        new FunckyCharacter((char) Integer.parseInt(token.unsignedValue(),
                                token.type().getRadix().getRadix())));
            case STRING:
                if (peek(input, union(Set.of(TokenType.PERIOD, TokenType.SPACE), follow)).type() == TokenType.PERIOD) {
                    consume(input, TokenType.PERIOD);
                    return new FunckyExpandedReference(engine, token.file(), token.line(), token.column(),
                            parseUri(token), consume(input, TokenType.SYMBOL).value());
                }
                return parseString(token.stringValue(), token);
            case SYMBOL:
                if (peek(input, union(Set.of(TokenType.PERIOD, TokenType.SPACE), follow)).type() == TokenType.PERIOD) {
                    consume(input, TokenType.PERIOD);
                    return new FunckyQualifiedReference(engine, token.file(), token.line(), token.column(),
                            token.value(), consume(input, TokenType.SYMBOL).value());
                }
                return token.value().equals(TYPE_VARIABLE)
                        ? new FunckyLiteral(engine, token.file(), token.line(), token.column(),
                        new FunckyTypeVariable())
                        : new FunckyLocalReference(engine, token.file(), token.line(), token.column(), token.value());
            case LEFT_PARENTHESIS:
                final FunckyExpression expression =
                        parseComplexExpression(input, Set.of(TokenType.RIGHT_PARENTHESIS));
                consume(input, TokenType.RIGHT_PARENTHESIS);
                return expression;
            case LEFT_SQUARE_BRACKET:
                if (peek(input, union(FIRST, Set.of(TokenType.RIGHT_SQUARE_BRACKET))).type()
                        == TokenType.RIGHT_SQUARE_BRACKET) {
                    consume(input, TokenType.RIGHT_SQUARE_BRACKET);
                    return parseList(List.of(), token);
                }
                final List<FunckyExpression> elements = new ArrayList<>();
                while (true) {
                    elements.add(parseComplexExpression(input, Set.of(TokenType.COMMA,
                            TokenType.RIGHT_SQUARE_BRACKET)));
                    if (consume(input, Set.of(TokenType.COMMA, TokenType.RIGHT_SQUARE_BRACKET)).type()
                            == TokenType.RIGHT_SQUARE_BRACKET) {
                        return parseList(elements, token);
                    }
                    consume(input, TokenType.SPACE);
                }
            case LEFT_CURLY_BRACKET:
                //                if (peek(input, union(FIRST, Set.of(TokenType.RIGHT_CURLY_BRACKET))).type() TODO
                //                        == TokenType.RIGHT_CURLY_BRACKET) {
                //                    consume(input, TokenType.RIGHT_CURLY_BRACKET);
                //                    return parseRecord(List.of(), token);
                //                }
                //                final List<FunckyExpression> components = new ArrayList();
                //                while (true) {
                //                    components.add(parseComplexExpression(input, Set.of(TokenType.COMMA,
                //                            TokenType.RIGHT_CURLY_BRACKET)));
                //                    if (consume(input, Set.of(TokenType.COMMA, TokenType.RIGHT_CURLY_BRACKET)).type()
                //                            == TokenType.RIGHT_CURLY_BRACKET) {
                //                        return parseRecord(components, token);
                //                    }
                //                    consume(input, TokenType.SPACE);
                //                }
        }
        throw new IllegalStateException(UNEXPECTED_TOKEN.formatted(token));
    }

    private FunckyLiteral parseString(final String string, final Token token) {
        return new FunckyLiteral(engine, token.file(), token.line(), token.column(),
                new FunckyList(FunckyListType.STRING, string.isEmpty() ? null
                        : new FunckyLiteral(engine, token.file(), token.line(), token.column(),
                        new FunckyCharacter(string.charAt(0))),
                        string.isEmpty() ? null : parseString(string.substring(1), token)));
    }

    private URI parseUri(final Token string) throws InvalidUriException {
        try {
            return new URI(string.stringValue());
        } catch (final URISyntaxException e) {
            throw new InvalidUriException(string);
        }
    }

    private FunckyLiteral parseList(final List<FunckyExpression> elements,
            final Token leftSquareBracket) {
        final FunckyExpression head = elements.isEmpty() ? null : elements.getFirst();
        final FunckyLiteral tail = elements.isEmpty() ? null
                : parseList(elements.subList(1, elements.size()), leftSquareBracket);
        return new FunckyLiteral(engine, leftSquareBracket.file(), leftSquareBracket.line(),
                leftSquareBracket.column(),
                new FunckyList(new FunckyListType(new FunckyLiteral(new FunckyTypeVariable())), head, tail));
    }

    //    private FunckyLiteral parseRecord(final List<FunckyExpression> components, final Token leftCurlyBracket) {
    //        final List<FunckyType> types = new ArrayList();
    //        for (final FunckyExpression component : components) {
    //            types.add(component.getType());
    //        }
    //        return new FunckyLiteral(leftCurlyBracket.file(), leftCurlyBracket.line(), leftCurlyBracket.column(),
    //                new FunckyRecord(engine.getContext(), components)); // TODO cleanup
    //    }

    private Token consume(final Queue<Token> input, final Set<TokenType> expected) throws UnexpectedTokenException {
        final Token token = peek(input, expected);
        input.remove();
        return token;
    }

    private Token consume(final Queue<Token> input, final TokenType expected) throws UnexpectedTokenException {
        return consume(input, Set.of(expected));
    }

    private Token peek(final Queue<Token> input, final Set<TokenType> expected) throws UnexpectedTokenException {
        final Token token = Objects.requireNonNull(input.peek());
        if (expected.contains(token.type())) {
            return token;
        }
        throw new UnexpectedTokenException(token, new TreeSet<>(expected));
    }

    private List<String> log(final FunckyExpression expression) {
        final List<String> logs = new ArrayList<>();
        if (expression != null) {
            logs.add(LOG_EXPRESSION.formatted(expression.getClass().getSimpleName(), expression, expression.getFile(),
                    expression.getLine(), expression.getColumn()));
            if (expression instanceof FunckyApplication application) {
                final List<String> functionLogs = log(application.getFunction());
                logs.add(INDENTATION_INTERMEDIATE + functionLogs.getFirst());
                for (int i = 1; i < functionLogs.size(); i++) {
                    logs.add(INDENTATION_CONTINUE + functionLogs.get(i));
                }
                final List<String> argumentLogs = log(application.getArgument());
                logs.add(INDENTATION_FINAL + argumentLogs.getFirst());
                for (int i = 1; i < argumentLogs.size(); i++) {
                    logs.add(INDENTATION_EMPTY + argumentLogs.get(i));
                }
            }
        }
        return logs;
    }

    private List<String> log(final FunckyScript script) {
        final List<String> logs = new ArrayList<>();
        logs.add(LOG_SCRIPT.formatted(script.getFile()));
        for (int i = 0; i < script.getImports().size() - 1; i++) {
            logs.add(INDENTATION_INTERMEDIATE + LOG_IMPORT.formatted(script.getImports().get(i),
                    script.getImports().get(i).file(), script.getImports().get(i).line()));
        }
        if (!script.getImports().isEmpty()) {
            logs.add((script.getDefinitions().isEmpty() ? INDENTATION_FINAL : INDENTATION_INTERMEDIATE)
                    + LOG_IMPORT.formatted(script.getImports().getLast(), script.getImports().getLast().file(),
                    script.getImports().getLast().line()));
        }
        for (int i = 0; i < script.getDefinitions().size() - 1; i++) {
            logs.add(INDENTATION_INTERMEDIATE + LOG_DEFINITION.formatted(script.getDefinitions().get(i), script.getDefinitions().get(i).file(),
                    script.getDefinitions().get(i).line()));
            final List<String> expressionLogs = log(script.getDefinitions().get(i).expression());
            logs.add(INDENTATION_CONTINUE + INDENTATION_FINAL + expressionLogs.getFirst());
            for (int j = 1; j < expressionLogs.size(); j++) {
                logs.add(INDENTATION_CONTINUE + INDENTATION_EMPTY + expressionLogs.get(j));
            }
        }
        if (!script.getDefinitions().isEmpty()) {
            logs.add(INDENTATION_FINAL + LOG_DEFINITION.formatted(script.getDefinitions().getLast(),
                    script.getDefinitions().getLast().file(), script.getDefinitions().getLast().line()));
            final List<String> expressionLogs = log(script.getDefinitions().getLast().expression());
            logs.add(INDENTATION_EMPTY + INDENTATION_FINAL + expressionLogs.getFirst());
            for (int j = 1; j < expressionLogs.size(); j++) {
                logs.add(INDENTATION_EMPTY + INDENTATION_EMPTY + expressionLogs.get(j));
            }
        }
        return logs;
    }
}
