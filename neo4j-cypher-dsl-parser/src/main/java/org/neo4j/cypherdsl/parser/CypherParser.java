/*
 * Copyright (c) 2019-2026 "Neo4j,"
 * Neo4j Sweden AB [https://neo4j.com]
 *
 * This file is part of Neo4j.
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package org.neo4j.cypherdsl.parser;

import java.util.List;
import java.util.function.Function;

import org.antlr.v4.runtime.BaseErrorListener;
import org.antlr.v4.runtime.CharStreams;
import org.antlr.v4.runtime.CommonTokenStream;
import org.antlr.v4.runtime.ParserRuleContext;
import org.antlr.v4.runtime.RecognitionException;
import org.antlr.v4.runtime.Recognizer;
import org.antlr.v4.runtime.Token;
import org.antlr.v4.runtime.tree.ErrorNode;
import org.antlr.v4.runtime.tree.ParseTreeListener;
import org.antlr.v4.runtime.tree.TerminalNode;
import org.apiguardian.api.API;
import org.neo4j.cypher.internal.parser.v25.Cypher25Lexer;
import org.neo4j.cypher.internal.parser.v25.Cypher25Parser;
import org.neo4j.cypherdsl.core.Clause;
import org.neo4j.cypherdsl.core.Expression;
import org.neo4j.cypherdsl.core.Node;
import org.neo4j.cypherdsl.core.RelationshipPattern;
import org.neo4j.cypherdsl.core.Statement;

import static org.apiguardian.api.API.Status.STABLE;

/**
 * Main entrypoint to a Cypher parser that produces Cypher-DSL statements.
 *
 * @author Michael J. Simons
 * @since 2021.3.0
 */
@API(status = STABLE, since = "2021.3.0")
public final class CypherParser {

	/**
	 * Message used for all administration, schema and show commands.
	 */
	static final String UNSUPPORTED_COMMAND = "Administration, schema and show commands are not supported by the Cypher-DSL";

	/**
	 * Not to be instantiated.
	 */
	private CypherParser() {
	}

	/**
	 * Parses a single node.
	 * @param input a Cypher fragment
	 * @return a node
	 * @see #parseNode(String, Options)
	 */
	public static Node parseNode(String input) {
		return parseNode(input, Options.defaultOptions());
	}

	/**
	 * Parses a Cypher fragment describing a Node-pattern into a {@link Node} instance.
	 * @param input a Cypher fragment
	 * @param options options for the parser
	 * @return a node
	 */
	public static Node parseNode(String input, Options options) {

		return handle(input, options, Cypher25Parser::nodePattern, CypherDslParseTreeWalker::visitNodePattern).value();
	}

	/**
	 * Parses a single relationship.
	 * @param input a Cypher fragment
	 * @return a relationship pattern or chain of relationship pattern
	 * @see #parseNode(String, Options)
	 */
	public static RelationshipPattern parseRelationship(String input) {
		return parseRelationship(input, Options.defaultOptions());
	}

	/**
	 * Parses a Cypher fragment describing a relationship into a
	 * {@link RelationshipPattern} instance.
	 * @param input a Cypher fragment
	 * @param options options for the parser
	 * @return a relationship pattern or chain of relationship pattern
	 */
	public static RelationshipPattern parseRelationship(String input, Options options) {

		return handle(input, options, Cypher25Parser::pattern,
				(walker, parseTree) -> (RelationshipPattern) walker.visitPattern(parseTree));
	}

	/**
	 * Parses a full expression.
	 * @param input a Cypher fragment of an expression
	 * @return a valid Cypher-DSL expression instance
	 * @see #parseExpression(String, Options)
	 */
	public static Expression parseExpression(String input) {
		return parseExpression(input, Options.defaultOptions());
	}

	/**
	 * Parses a Cypher expression into an {@link Expression}.
	 * @param input a Cypher fragment of an expression
	 * @param options options for the parser
	 * @return a valid Cypher-DSL expression instance
	 */
	public static Expression parseExpression(String input, Options options) {

		return handle(input, options, Cypher25Parser::expression, CypherDslParseTreeWalker::visitExpression);
	}

	/**
	 * Parses a single clause.
	 * @param input a Cypher fragment containing a valid clause
	 * @return a {@link Clause} instance
	 * @see #parseClause(String, Options)
	 */
	public static Clause parseClause(String input) {
		return parseClause(input, Options.defaultOptions());
	}

	/**
	 * Parses a fragment into a {@link Clause} that can be put together into a whole
	 * statement via {@link Statement#of(List)}.
	 * @param input a Cypher fragment containing a valid clause
	 * @param options options for the parser
	 * @return a {@link Clause} instance
	 */
	public static Clause parseClause(String input, Options options) {

		return handle(input, options, Cypher25Parser::clause,
				(walker, parseTree) -> walker.visitClause(parseTree).toClause());
	}

	/**
	 * Parses a full statement.
	 * @param input string representing a statement
	 * @return a {@link Statement} statement.
	 * @see #parseStatement(String, Options)
	 */
	public static Statement parseStatement(String input) {
		return parseStatement(input, Options.defaultOptions());
	}

	/**
	 * Parses a whole statement into a renderable Cypher-DSL {@link Statement}. The
	 * statement might be used in a subquery, with a union or maybe just rewritten.
	 * @param input string representing a statement
	 * @param options options for the parser
	 * @return a {@link Statement} statement.
	 */
	public static Statement parseStatement(String input, Options options) {

		return handle(input, options, parser -> {
			var statement = parser.statement();
			var tokens = parser.getTokenStream();
			var next = tokens.LT(1);
			if (next.getType() == Cypher25Lexer.SEMICOLON) {
				next = tokens.LT(2);
			}
			if (next.getType() != Token.EOF) {
				throw new CyperDslParseException(
						new SyntaxException("Invalid input '%s' (line %d, column %d): expected end of input"
							.formatted(next.getText(), next.getLine(), next.getCharPositionInLine() + 1), null));
			}
			return statement;
		}, CypherDslParseTreeWalker::visitStatement);
	}

	/**
	 * Parses a {@link String} into a {@link Statement}.
	 * @param input string representing a statement
	 * @return a {@link Statement} statement.
	 * @see #parseStatement(String)
	 */
	public static Statement parse(String input) {
		return parse(input, Options.defaultOptions());
	}

	/**
	 * Parses a {@link String} into a {@link Statement}.
	 * @param input string representing a statement
	 * @param options options for the parser
	 * @return a {@link Statement} statement.
	 * @see #parseStatement(String, Options)
	 */
	public static Statement parse(String input, Options options) {
		return parseStatement(input, options);
	}

	/**
	 * Parses the input with the given entry rule of Neo4j's Cypher 25 parser and then
	 * transforms the resulting parse tree into Cypher-DSL elements. Like Neo4j's JavaCC
	 * based parser that was used before, the entry rules are not required to consume the
	 * whole input.
	 * @param input the Cypher fragment to parse
	 * @param options the options for the parser
	 * @param entryRule the rule to start parsing
	 * @param transformation the transformation of the parse tree
	 * @param <C> the type of the parse tree for the entry rule
	 * @param <T> the type of the result
	 * @return the transformed parse tree
	 */
	private static <C extends ParserRuleContext, T> T handle(String input, Options options,
			Function<Cypher25Parser, C> entryRule, ParseTreeTransformation<C, T> transformation) {
		try {
			var lexer = new Cypher25Lexer(CharStreams.fromString(input));
			lexer.removeErrorListeners();
			lexer.addErrorListener(ThrowingErrorListener.INSTANCE);

			var parser = new Cypher25Parser(new CommonTokenStream(lexer));
			parser.removeErrorListeners();
			parser.addErrorListener(ThrowingErrorListener.INSTANCE);
			parser.addParseListener(UnsupportedConstructsListener.INSTANCE);

			var parseTree = entryRule.apply(parser);
			var walker = new CypherDslParseTreeWalker(CypherDslASTFactory.getInstance(options));
			return transformation.apply(walker, parseTree);
		}
		catch (CyperDslParseException | IllegalArgumentException ex) {
			throw ex;
		}
		catch (UnsupportedOperationException ex) {
			throw new UnsupportedCypherException(input, ex);
		}
		catch (Exception ex) {
			throw new RuntimeException("Unexpected exception", ex);
		}
	}

	@FunctionalInterface
	private interface ParseTreeTransformation<C extends ParserRuleContext, T> {

		T apply(CypherDslParseTreeWalker walker, C parseTree);

	}

	/**
	 * Turns all syntax errors reported by the lexer or parser into an immediate
	 * {@link CyperDslParseException}, which stops the parsing process.
	 */
	private static final class ThrowingErrorListener extends BaseErrorListener {

		static final ThrowingErrorListener INSTANCE = new ThrowingErrorListener();

		@Override
		public void syntaxError(Recognizer<?, ?> recognizer, Object offendingSymbol, int line, int charPositionInLine,
				String msg, RecognitionException e) {
			throw new CyperDslParseException(new SyntaxException(
					"Invalid input (line %d, column %d): %s".formatted(line, charPositionInLine + 1, msg), e));
		}

	}

	/**
	 * The cause of a {@link CyperDslParseException}, describing the syntax error.
	 */
	private static final class SyntaxException extends RuntimeException {

		@java.io.Serial
		private static final long serialVersionUID = 1L;

		SyntaxException(String message, Throwable cause) {
			super(message, cause);
		}

	}

	/**
	 * Rejects constructs that the Cypher-DSL does not support as soon as the parser
	 * enters them, before any syntax error in the rest of the construct can be reported.
	 */
	private static final class UnsupportedConstructsListener implements ParseTreeListener {

		static final UnsupportedConstructsListener INSTANCE = new UnsupportedConstructsListener();

		@Override
		public void enterEveryRule(ParserRuleContext ctx) {
			var ruleIndex = ctx.getRuleIndex();
			if (ruleIndex == Cypher25Parser.RULE_command || ruleIndex == Cypher25Parser.RULE_composableCommandClauses) {
				throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
			}
		}

		@Override
		public void visitTerminal(TerminalNode node) {
			// Nothing to do here
		}

		@Override
		public void visitErrorNode(ErrorNode node) {
			// Nothing to do here
		}

		@Override
		public void exitEveryRule(ParserRuleContext ctx) {
			// Nothing to do here
		}

	}

}
