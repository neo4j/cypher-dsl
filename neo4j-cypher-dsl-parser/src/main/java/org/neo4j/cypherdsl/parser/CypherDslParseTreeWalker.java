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

import java.util.ArrayList;
import java.util.List;
import java.util.function.Function;
import java.util.function.UnaryOperator;

import org.antlr.v4.runtime.ParserRuleContext;
import org.antlr.v4.runtime.Token;
import org.antlr.v4.runtime.tree.ParseTree;
import org.antlr.v4.runtime.tree.RuleNode;
import org.antlr.v4.runtime.tree.TerminalNode;
import org.apiguardian.api.API;
import org.neo4j.cypher.internal.parser.v25.Cypher25Parser;
import org.neo4j.cypher.internal.parser.v25.Cypher25ParserBaseVisitor;
import org.neo4j.cypherdsl.core.AliasedExpression;
import org.neo4j.cypherdsl.core.Expression;
import org.neo4j.cypherdsl.core.Hint;
import org.neo4j.cypherdsl.core.Labels;
import org.neo4j.cypherdsl.core.Operator;
import org.neo4j.cypherdsl.core.Parameter;
import org.neo4j.cypherdsl.core.PatternElement;
import org.neo4j.cypherdsl.core.PatternSelector;
import org.neo4j.cypherdsl.core.Property;
import org.neo4j.cypherdsl.core.QuantifiedPathPattern;
import org.neo4j.cypherdsl.core.SortItem;
import org.neo4j.cypherdsl.core.Statement;
import org.neo4j.cypherdsl.core.Where;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.ExtendedWhen;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.HintIndexType;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.MergeActionType;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.StringPos;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.TrimSpecification;

import static org.apiguardian.api.API.Status.INTERNAL;

/**
 * Visits the parse tree created by Neo4j's ANTLR based Cypher 25 parser and drives the
 * {@link CypherDslASTFactory}.
 * <p>
 * Every rule that the Cypher-DSL supports is handled by a dedicated {@code visitXXX}
 * method. All other rules end up in {@link #visitChildren(RuleNode)}, which rejects them
 * as unsupported. Rules that only choose between alternatives are dispatched through
 * {@link #visit(ParseTree)}.
 * <p>
 * Comparisons and postfix operators can only be built once their left-hand side is known,
 * they are returned as {@link UnaryOperator unary operators} on that left-hand side.
 *
 * @author Michael J. Simons
 * @since 2026.0.0
 */
@API(status = INTERNAL, since = "2026.0.0")
final class CypherDslParseTreeWalker extends Cypher25ParserBaseVisitor<Object> {

	private final CypherDslASTFactory factory;

	/**
	 * The type of entity the label expression currently being visited refers to.
	 */
	private EntityType entityType = EntityType.UNKNOWN;

	/**
	 * Whether the label expression currently being visited was introduced with
	 * {@code IS}.
	 */
	private boolean containsIs;

	CypherDslParseTreeWalker(CypherDslASTFactory factory) {
		this.factory = factory;
	}

	@Override
	public Object visitChildren(RuleNode node) {
		throw new UnsupportedOperationException();
	}

	// Statements and clauses

	@Override
	public Statement visitStatement(Cypher25Parser.StatementContext ctx) {
		if (ctx.command() != null) {
			throw new UnsupportedOperationException(CypherParser.UNSUPPORTED_COMMAND);
		}
		return visitQueryWithLocalDefinitions(ctx.queryWithLocalDefinitions());
	}

	@Override
	public Statement visitQueryWithLocalDefinitions(Cypher25Parser.QueryWithLocalDefinitionsContext ctx) {
		if (!ctx.localDefinition().isEmpty()) {
			throw new UnsupportedOperationException("Local procedure or function definitions are not supported.");
		}
		return visitNextStatement(ctx.nextStatement());
	}

	@Override
	public Statement visitNextStatement(Cypher25Parser.NextStatementContext ctx) {
		var regularQueries = ctx.regularQuery();
		if (regularQueries.size() == 1) {
			return visitRegularQuery(regularQueries.get(0));
		}
		var statements = new ArrayList<Statement>(regularQueries.size());
		for (var regularQuery : regularQueries) {
			statements.add(visitRegularQuery(regularQuery));
		}
		return this.factory.newSequentialQuery(statements);
	}

	@Override
	public Statement visitRegularQuery(Cypher25Parser.RegularQueryContext ctx) {
		if (ctx.when() != null) {
			throw new UnsupportedOperationException("Conditional queries (WHEN ... THEN ... ELSE) are not supported.");
		}
		return visitUnion(ctx.union());
	}

	@Override
	public Statement visitUnion(Cypher25Parser.UnionContext ctx) {
		Statement result = null;
		InputPosition unionPosition = null;
		boolean all = false;
		for (var child : ctx.children) {
			if (child instanceof Cypher25Parser.SingleQueryContext singleQuery) {
				var rhs = visitSingleQuery(singleQuery);
				result = (result != null) ? this.factory.newUnion(unionPosition, result, rhs, all) : rhs;
			}
			else if (child instanceof TerminalNode terminalNode) {
				switch (terminalNode.getSymbol().getType()) {
					case Cypher25Parser.UNION -> {
						unionPosition = pos(terminalNode);
						all = false;
					}
					case Cypher25Parser.ALL -> all = true;
					default -> {
						// DISTINCT is the default
					}
				}
			}
		}
		return result;
	}

	@Override
	public Statement visitSingleQuery(Cypher25Parser.SingleQueryContext ctx) {
		if (ctx.queryWithLocalDefinitions() != null) {
			throw new UnsupportedOperationException("Nested query blocks ({ ... }) are not supported.");
		}
		return this.factory.newSingleQuery(pos(ctx), visitAll(ctx.clause(), this::visitClause));
	}

	@Override
	public ClauseOrReturnFactory visitClause(Cypher25Parser.ClauseContext ctx) {
		return (ClauseOrReturnFactory) visit(ctx.getChild(0));
	}

	@Override
	public ClauseOrReturnFactory visitUseClause(Cypher25Parser.UseClauseContext ctx) {
		throw new UnsupportedOperationException("The USE clause is not supported.");
	}

	@Override
	public ClauseOrReturnFactory visitFinishClause(Cypher25Parser.FinishClauseContext ctx) {
		return this.factory.newFinishClause(pos(ctx));
	}

	@Override
	public ClauseOrReturnFactory visitReturnClause(Cypher25Parser.ReturnClauseContext ctx) {
		return visitReturnBody(ctx.returnBody());
	}

	@Override
	public ClauseOrReturnFactory visitCreateClause(Cypher25Parser.CreateClauseContext ctx) {
		return this.factory.createClause(pos(ctx), visitPatternList(ctx.patternList()));
	}

	@Override
	public ClauseOrReturnFactory visitInsertClause(Cypher25Parser.InsertClauseContext ctx) {
		throw new UnsupportedOperationException("The INSERT clause is not supported.");
	}

	@Override
	public ClauseOrReturnFactory visitDeleteClause(Cypher25Parser.DeleteClauseContext ctx) {
		return this.factory.deleteClause(pos(ctx), ctx.DETACH() != null, visitAll(ctx.expression(), this::expression));
	}

	@Override
	public ClauseOrReturnFactory visitSetClause(Cypher25Parser.SetClauseContext ctx) {
		return this.factory.setClause(pos(ctx), visitAll(ctx.setItem(), this::expression));
	}

	@Override
	public ClauseOrReturnFactory visitRemoveClause(Cypher25Parser.RemoveClauseContext ctx) {
		return this.factory.removeClause(pos(ctx), visitAll(ctx.removeItem(), this::expression));
	}

	@Override
	public ClauseOrReturnFactory visitMatchClause(Cypher25Parser.MatchClauseContext ctx) {
		requireNoMatchMode(ctx.matchMode());
		if (ctx.searchClause() != null) {
			throw new UnsupportedOperationException("The SEARCH subclause of MATCH is not supported.");
		}
		var patterns = visitPatternList(ctx.patternList());
		var hints = ctx.hint().isEmpty() ? null : visitAll(ctx.hint(), this::visitHint);
		return this.factory.matchClause(pos(ctx), ctx.OPTIONAL() != null, patterns, pos(ctx.patternList()), hints,
				visitOrNull(ctx.whereClause()));
	}

	@Override
	public ClauseOrReturnFactory visitMergeClause(Cypher25Parser.MergeClauseContext ctx) {
		var pattern = visitPattern(ctx.pattern());
		var setClauses = new ArrayList<ClauseOrReturnFactory>();
		var actionTypes = new ArrayList<MergeActionType>();
		var positions = new ArrayList<InputPosition>();
		for (var mergeAction : ctx.mergeAction()) {
			setClauses.add(visitSetClause(mergeAction.setClause()));
			actionTypes.add((mergeAction.MATCH() != null) ? MergeActionType.OnMatch : MergeActionType.OnCreate);
			positions.add(pos(mergeAction));
		}
		return this.factory.mergeClause(pos(ctx), pattern, setClauses, actionTypes, positions);
	}

	@Override
	public ClauseOrReturnFactory visitWithClause(Cypher25Parser.WithClauseContext ctx) {
		var returnClause = visitReturnBody(ctx.returnBody());
		return this.factory.withClause(pos(ctx), returnClause, visitOrNull(ctx.whereClause()));
	}

	@Override
	public ClauseOrReturnFactory visitFilterClause(Cypher25Parser.FilterClauseContext ctx) {
		return this.factory.filterClause(pos(ctx), expression(ctx.expression()));
	}

	@Override
	public ClauseOrReturnFactory visitUnwindClause(Cypher25Parser.UnwindClauseContext ctx) {
		return this.factory.unwindClause(pos(ctx), expression(ctx.expression()), visitVariable(ctx.variable()));
	}

	@Override
	public ClauseOrReturnFactory visitForListClause(Cypher25Parser.ForListClauseContext ctx) {
		throw new UnsupportedOperationException("The FOR clause is not supported.");
	}

	@Override
	public ClauseOrReturnFactory visitLetClause(Cypher25Parser.LetClauseContext ctx) {
		var items = new ArrayList<AliasedExpression>(ctx.letItem().size());
		for (var item : ctx.letItem()) {
			items.add(this.factory.letItem(pos(item), visitVariable(item.variable()), expression(item.expression())));
		}
		return this.factory.letClause(pos(ctx), items);
	}

	@Override
	public ClauseOrReturnFactory visitCallClause(Cypher25Parser.CallClauseContext ctx) {
		var procedureName = ctx.procedureName();
		var namespace = visitNamespace(procedureName.namespace());
		var name = name(procedureName.symbolicNameString());
		var arguments = (ctx.LPAREN() != null) ? visitAll(ctx.procedureArgument(), this::expression) : null;
		var resultItems = (ctx.YIELD() != null && ctx.TIMES() == null)
				? visitAll(ctx.procedureResultItem(), this::visitProcedureResultItem) : null;
		return this.factory.callClause(pos(ctx), pos(procedureName), pos(procedureName.symbolicNameString()),
				posOrNull(ctx.YIELD()), namespace, name, arguments, ctx.TIMES() != null, resultItems,
				visitOrNull(ctx.whereClause()), ctx.OPTIONAL() != null);
	}

	@Override
	public Expression visitProcedureArgument(Cypher25Parser.ProcedureArgumentContext ctx) {
		return expression(ctx.expression());
	}

	@Override
	public Expression visitProcedureResultItem(Cypher25Parser.ProcedureResultItemContext ctx) {
		var alias = (ctx.yieldItemAlias != null) ? visitVariable(ctx.yieldItemAlias) : null;
		return this.factory.callResultItem(pos(ctx), name(ctx.yieldItemName), alias);
	}

	@Override
	public ClauseOrReturnFactory visitSubqueryClause(Cypher25Parser.SubqueryClauseContext ctx) {
		var scope = ctx.subqueryScope();
		var hasScope = scope != null || !startsWithWith(ctx.queryWithLocalDefinitions());
		var importingAll = scope != null && scope.TIMES() != null;
		var variables = (scope != null) ? visitAll(scope.variable(), this::expression) : new ArrayList<Expression>();
		var subquery = visitQueryWithLocalDefinitions(ctx.queryWithLocalDefinitions());
		if (ctx.subqueryInTransactionsParameters() != null) {
			throw new UnsupportedOperationException(
					"Subqueries in transactions (CALL { ... } IN TRANSACTIONS) are not supported.");
		}
		return this.factory.subqueryClause(pos(ctx), subquery, importingAll, hasScope, variables,
				ctx.OPTIONAL() != null);
	}

	private static boolean startsWithWith(Cypher25Parser.QueryWithLocalDefinitionsContext ctx) {
		var union = ctx.nextStatement().regularQuery(0).union();
		if (union == null) {
			return false;
		}
		var clauses = union.singleQuery(0).clause();
		return !clauses.isEmpty() && clauses.get(0).withClause() != null;
	}

	@Override
	public ClauseOrReturnFactory visitLoadCSVClause(Cypher25Parser.LoadCSVClauseContext ctx) {
		var source = expression(ctx.expression());
		var v = visitVariable(ctx.variable());
		String fieldTerminator = visitOrNull(ctx.stringLiteral());
		return this.factory.loadCsvClause(pos(ctx), ctx.HEADERS() != null, source, v, fieldTerminator);
	}

	@Override
	public ClauseOrReturnFactory visitForeachClause(Cypher25Parser.ForeachClauseContext ctx) {
		var v = visitVariable(ctx.variable());
		var list = expression(ctx.expression());
		return this.factory.foreachClause(pos(ctx), v, list, visitAll(ctx.clause(), this::visitClause));
	}

	@Override
	public ClauseOrReturnFactory visitOrderBySkipLimitClause(Cypher25Parser.OrderBySkipLimitClauseContext ctx) {
		var orderBy = (ctx.orderBy() != null) ? visitOrderBy(ctx.orderBy()) : new ArrayList<SortItem>();
		Expression skip = visitOrNull(ctx.skip());
		Expression limit = visitOrNull(ctx.limit());
		return this.factory.orderBySkipLimitClause(pos(ctx), orderBy, posOrNull(ctx.orderBy()), skip,
				posOrNull(ctx.skip()), limit, posOrNull(ctx.limit()));
	}

	// Parts of clauses

	@Override
	public ClauseOrReturnFactory visitReturnBody(Cypher25Parser.ReturnBodyContext ctx) {
		var distinct = ctx.DISTINCT() != null;
		var returnItems = visitReturnItems(ctx.returnItems());
		var orderBy = (ctx.orderBy() != null) ? visitOrderBy(ctx.orderBy()) : new ArrayList<SortItem>();
		Expression skip = visitOrNull(ctx.skip());
		Expression limit = visitOrNull(ctx.limit());
		return this.factory.newReturnClause(pos(ctx), distinct, returnItems, orderBy, posOrNull(ctx.orderBy()), skip,
				posOrNull(ctx.skip()), limit, posOrNull(ctx.limit()));
	}

	@Override
	public List<ClauseOrReturnFactory.ReturnExpressionFactory> visitReturnItems(Cypher25Parser.ReturnItemsContext ctx) {
		return this.factory.newReturnItems(pos(ctx), ctx.TIMES() != null,
				visitAll(ctx.returnItem(), this::visitReturnItem));
	}

	@Override
	public ClauseOrReturnFactory.ReturnExpressionFactory visitReturnItem(Cypher25Parser.ReturnItemContext ctx) {
		var e = expression(ctx.expression());
		if (ctx.variable() != null) {
			return this.factory.newReturnItem(pos(ctx), e, visitVariable(ctx.variable()));
		}
		return this.factory.newReturnItem(pos(ctx), e, ctx.expression().getStart().getStartIndex(),
				ctx.expression().getStop().getStopIndex());
	}

	@Override
	public List<SortItem> visitOrderBy(Cypher25Parser.OrderByContext ctx) {
		return visitAll(ctx.orderItem(), this::visitOrderItem);
	}

	@Override
	public SortItem visitOrderItem(Cypher25Parser.OrderItemContext ctx) {
		var e = expression(ctx.expression());
		return (ctx.descToken() != null) ? this.factory.orderDesc(pos(ctx), e) : this.factory.orderAsc(pos(ctx), e);
	}

	@Override
	public Expression visitSkip(Cypher25Parser.SkipContext ctx) {
		return expression(ctx.expression());
	}

	@Override
	public Expression visitLimit(Cypher25Parser.LimitContext ctx) {
		return expression(ctx.expression());
	}

	@Override
	public Where visitWhereClause(Cypher25Parser.WhereClauseContext ctx) {
		return this.factory.whereClause(pos(ctx), expression(ctx.expression()));
	}

	@Override
	public Expression visitSetProp(Cypher25Parser.SetPropContext ctx) {
		var target = visitExpression2(ctx.expression2());
		var value = expression(ctx.expression());
		return isDynamicProperty(ctx.expression2()) ? this.factory.setDynamicProperty(target, value)
				: this.factory.setProperty((Property) target, value);
	}

	@Override
	public Expression visitSetProps(Cypher25Parser.SetPropsContext ctx) {
		var v = visitVariable(ctx.variable());
		return this.factory.setVariable(v, expression(ctx.expression()));
	}

	@Override
	public Expression visitAddProp(Cypher25Parser.AddPropContext ctx) {
		var v = visitVariable(ctx.variable());
		return this.factory.addAndSetVariable(v, expression(ctx.expression()));
	}

	@Override
	public Expression visitSetLabels(Cypher25Parser.SetLabelsContext ctx) {
		var v = visitVariable(ctx.variable());
		var labels = visitNodeLabels(ctx.nodeLabels());
		return this.factory.setLabels(v, labels.staticLabels, labels.dynamicLabels, false);
	}

	@Override
	public Expression visitSetLabelsIs(Cypher25Parser.SetLabelsIsContext ctx) {
		var v = visitVariable(ctx.variable());
		var labels = visitNodeLabelsIs(ctx.nodeLabelsIs());
		return this.factory.setLabels(v, labels.staticLabels, labels.dynamicLabels, true);
	}

	@Override
	public Expression visitRemoveProp(Cypher25Parser.RemovePropContext ctx) {
		var target = visitExpression2(ctx.expression2());
		return isDynamicProperty(ctx.expression2()) ? this.factory.removeDynamicProperty(target)
				: this.factory.removeProperty((Property) target);
	}

	@Override
	public Expression visitRemoveLabels(Cypher25Parser.RemoveLabelsContext ctx) {
		var v = visitVariable(ctx.variable());
		var labels = visitNodeLabels(ctx.nodeLabels());
		return this.factory.removeLabels(v, labels.staticLabels, labels.dynamicLabels, false);
	}

	@Override
	public Expression visitRemoveLabelsIs(Cypher25Parser.RemoveLabelsIsContext ctx) {
		var v = visitVariable(ctx.variable());
		var labels = visitNodeLabelsIs(ctx.nodeLabelsIs());
		return this.factory.removeLabels(v, labels.staticLabels, labels.dynamicLabels, true);
	}

	@Override
	public NodeLabels visitNodeLabels(Cypher25Parser.NodeLabelsContext ctx) {
		return nodeLabels(ctx);
	}

	@Override
	public NodeLabels visitNodeLabelsIs(Cypher25Parser.NodeLabelsIsContext ctx) {
		return nodeLabels(ctx);
	}

	/**
	 * Collects static and dynamic labels for {@code SET} and {@code REMOVE}, static ones
	 * are visited as {@link StringPos}, dynamic ones as {@link Expression}.
	 * @param ctx either {@code nodeLabels} or {@code nodeLabelsIs}
	 * @return the labels
	 */
	private NodeLabels nodeLabels(ParserRuleContext ctx) {
		var result = new NodeLabels();
		for (var child : ctx.children) {
			if (child instanceof TerminalNode) {
				continue;
			}
			var label = visit(child);
			if (label instanceof StringPos staticLabel) {
				result.staticLabels.add(staticLabel);
			}
			else {
				result.dynamicLabels.add((Expression) label);
			}
		}
		return result;
	}

	@Override
	public StringPos visitLabelType(Cypher25Parser.LabelTypeContext ctx) {
		return visitSymbolicNameString(ctx.symbolicNameString());
	}

	@Override
	public Expression visitDynamicLabelType(Cypher25Parser.DynamicLabelTypeContext ctx) {
		return visitDynamicExpression(ctx.dynamicExpression());
	}

	@Override
	public Expression visitDynamicExpression(Cypher25Parser.DynamicExpressionContext ctx) {
		return expression(ctx.expression());
	}

	private static void requireNoMatchMode(Cypher25Parser.MatchModeContext ctx) {
		if (ctx != null) {
			throw new UnsupportedOperationException(
					"Match modes (REPEATABLE ELEMENTS, DIFFERENT RELATIONSHIPS) are not supported.");
		}
	}

	@Override
	public Hint visitHint(Cypher25Parser.HintContext ctx) {
		if (ctx.JOIN() != null) {
			var variables = new ArrayList<Expression>();
			for (var name : ctx.nonEmptyNameList().symbolicNameString()) {
				variables.add(this.factory.newVariable(pos(name), name(name)));
			}
			return this.factory.usingJoin(pos(ctx), variables);
		}
		else if (ctx.SCAN() != null) {
			var v = visitVariable(ctx.variable());
			return this.factory.usingScan(pos(ctx), v, name(ctx.labelOrRelType().symbolicNameString()));
		}
		else if (ctx.INDEX() != null) {
			HintIndexType indexType;
			if (ctx.TEXT() != null) {
				indexType = HintIndexType.TEXT;
			}
			else if (ctx.RANGE() != null) {
				indexType = HintIndexType.RANGE;
			}
			else if (ctx.POINT() != null) {
				indexType = HintIndexType.POINT;
			}
			else {
				indexType = HintIndexType.ANY;
			}
			var v = visitVariable(ctx.variable());
			var properties = visitAll(ctx.nonEmptyNameList().symbolicNameString(), CypherDslParseTreeWalker::name);
			return this.factory.usingIndexHint(pos(ctx), v, name(ctx.labelOrRelType().symbolicNameString()), properties,
					ctx.SEEK() != null, indexType);
		}
		throw new UnsupportedOperationException();
	}

	// Patterns

	@Override
	public List<PatternElement> visitPatternList(Cypher25Parser.PatternListContext ctx) {
		return visitAll(ctx.pattern(), this::visitPattern);
	}

	@Override
	public PatternElement visitPattern(Cypher25Parser.PatternContext ctx) {
		var v = (ctx.variable() != null) ? visitVariable(ctx.variable()) : null;
		PatternSelector selector = visitOrNull(ctx.pathPatternPrefix());
		var pattern = visitAnonymousPattern(ctx.anonymousPattern());
		if (v != null) {
			pattern = this.factory.namedPattern(v, pattern);
		}
		if (selector != null) {
			pattern = this.factory.patternWithSelector(selector, pattern);
		}
		return pattern;
	}

	@Override
	public PatternSelector visitAnyShortestPath(Cypher25Parser.AnyShortestPathContext ctx) {
		requireNoPathMode(ctx.pathMode());
		var k = nonNegativeInteger(ctx.nonNegativeIntegerSpecification());
		return this.factory.anyShortestPathSelector((k != null) ? k.getText() : null, posOrNull(k), pos(ctx));
	}

	@Override
	public PatternSelector visitAllShortestPath(Cypher25Parser.AllShortestPathContext ctx) {
		requireNoPathMode(ctx.pathMode());
		return this.factory.allShortestPathSelector(pos(ctx));
	}

	@Override
	public PatternSelector visitAnyPath(Cypher25Parser.AnyPathContext ctx) {
		requireNoPathMode(ctx.pathMode());
		var k = nonNegativeInteger(ctx.nonNegativeIntegerSpecification());
		return this.factory.anyPathSelector((k != null) ? k.getText() : null, posOrNull(k), pos(ctx));
	}

	@Override
	public PatternSelector visitAllPath(Cypher25Parser.AllPathContext ctx) {
		requireNoPathMode(ctx.pathMode());
		return this.factory.allPathSelector(pos(ctx));
	}

	@Override
	public PatternSelector visitShortestGroup(Cypher25Parser.ShortestGroupContext ctx) {
		requireNoPathMode(ctx.pathMode());
		var k = nonNegativeInteger(ctx.nonNegativeIntegerSpecification());
		return this.factory.shortestGroupsSelector((k != null) ? k.getText() : null, posOrNull(k), pos(ctx));
	}

	private static void requireNoPathMode(Cypher25Parser.PathModeContext ctx) {
		if (ctx != null) {
			throw new UnsupportedOperationException("Path modes (WALK, TRAIL, ACYCLIC) are not supported.");
		}
	}

	private static TerminalNode nonNegativeInteger(Cypher25Parser.NonNegativeIntegerSpecificationContext ctx) {
		if (ctx == null) {
			return null;
		}
		if (ctx.parameter() != null) {
			throw new UnsupportedOperationException(
					"Parameters are not supported as the number of paths in selectors.");
		}
		return ctx.UNSIGNED_DECIMAL_INTEGER();
	}

	@Override
	public PatternElement visitAnonymousPattern(Cypher25Parser.AnonymousPatternContext ctx) {
		if (ctx.shortestPathPattern() != null) {
			return visitShortestPathPattern(ctx.shortestPathPattern());
		}
		return this.factory.pathPattern(visitPatternElement(ctx.patternElement()));
	}

	@Override
	public PatternElement visitShortestPathPattern(Cypher25Parser.ShortestPathPatternContext ctx) {
		var patternElement = visitPatternElement(ctx.patternElement());
		if (ctx.SHORTEST_PATH() != null) {
			return this.factory.shortestPathPattern(pos(ctx), patternElement);
		}
		return this.factory.allShortestPathsPattern(pos(ctx), patternElement);
	}

	/**
	 * Visits all nodes, relationships and parenthesized paths of a pattern element. A
	 * relationship is kept pending until it is clear whether it is quantified or not.
	 * @param ctx the pattern element
	 * @return the pattern element
	 */
	@Override
	public PatternElement visitPatternElement(Cypher25Parser.PatternElementContext ctx) {
		var atoms = new ArrayList<PatternAtom>();
		PathAtom pendingRelationship = null;
		for (var child : ctx.children) {
			var atom = visit(child);
			if (atom instanceof QuantifiedPathPattern.Quantifier quantifier) {
				atoms.add(this.factory.quantifiedRelationship(pendingRelationship, quantifier));
				pendingRelationship = null;
				continue;
			}
			if (pendingRelationship != null) {
				atoms.add(pendingRelationship);
				pendingRelationship = null;
			}
			if (atom instanceof PathAtom relationship) {
				pendingRelationship = relationship;
			}
			else {
				atoms.add((PatternAtom) atom);
			}
		}
		if (pendingRelationship != null) {
			atoms.add(pendingRelationship);
		}
		return this.factory.patternElement(atoms);
	}

	@Override
	public PatternElement visitPathPatternNonEmpty(Cypher25Parser.PathPatternNonEmptyContext ctx) {
		var atoms = visitAll(ctx.children, child -> (PatternAtom) visit(child));
		return this.factory.pathPattern(this.factory.patternElement(atoms));
	}

	@Override
	public NodeAtom visitNodePattern(Cypher25Parser.NodePatternContext ctx) {
		var v = (ctx.variable() != null) ? visitVariable(ctx.variable()) : null;
		var labels = labelExpression(ctx.labelExpression(), EntityType.NODE);
		Expression properties = visitOrNull(ctx.properties());
		Expression predicate = visitOrNull(ctx.expression());
		return this.factory.nodePattern(pos(ctx), v, labels, properties, predicate);
	}

	@Override
	public PatternAtom visitParenthesizedPath(Cypher25Parser.ParenthesizedPathContext ctx) {
		var pattern = visitPattern(ctx.pattern());
		Expression where = visitOrNull(ctx.expression());
		var quantifier = (ctx.quantifier() != null) ? visitQuantifier(ctx.quantifier()) : null;
		return this.factory.parenthesizedPathPattern(pos(ctx), pattern, where, quantifier);
	}

	@Override
	public PathAtom visitRelationshipPattern(Cypher25Parser.RelationshipPatternContext ctx) {
		var v = (ctx.variable() != null) ? visitVariable(ctx.variable()) : null;
		var types = labelExpression(ctx.labelExpression(), EntityType.RELATIONSHIP);
		var pathLength = (ctx.pathLength() != null) ? visitPathLength(ctx.pathLength()) : null;
		Expression properties = visitOrNull(ctx.properties());
		Expression predicate = visitOrNull(ctx.expression());
		return this.factory.relationshipPattern(pos(ctx), ctx.leftArrow() != null, ctx.rightArrow() != null, v, types,
				pathLength, properties, predicate);
	}

	@Override
	public PathLength visitPathLength(Cypher25Parser.PathLengthContext ctx) {
		if (ctx.single != null) {
			var value = ctx.single.getText();
			return this.factory.pathLength(pos(ctx), pos(ctx.single), pos(ctx.single), value, value);
		}
		if (ctx.DOTDOT() != null) {
			return this.factory.pathLength(pos(ctx), posOrNull(ctx.from), posOrNull(ctx.to),
					(ctx.from != null) ? ctx.from.getText() : "", (ctx.to != null) ? ctx.to.getText() : "");
		}
		return this.factory.pathLength(pos(ctx), null, null, null, null);
	}

	@Override
	public QuantifiedPathPattern.Quantifier visitQuantifier(Cypher25Parser.QuantifierContext ctx) {
		if (ctx.PLUS() != null) {
			return this.factory.plusPathQuantifier(pos(ctx));
		}
		else if (ctx.TIMES() != null) {
			return this.factory.starPathQuantifier(pos(ctx));
		}
		else if (ctx.COMMA() == null) {
			throw new UnsupportedOperationException("Fixed quantifiers ({n}) are not supported.");
		}
		return this.factory.intervalPathQuantifier(pos(ctx), posOrNull(ctx.from), posOrNull(ctx.to),
				(ctx.from != null) ? ctx.from.getText() : null, (ctx.to != null) ? ctx.to.getText() : null);
	}

	@Override
	public Expression visitProperties(Cypher25Parser.PropertiesContext ctx) {
		return expression(ctx.getChild(0));
	}

	// Label expressions

	private Labels labelExpression(Cypher25Parser.LabelExpressionContext ctx, EntityType newEntityType) {
		if (ctx == null) {
			return null;
		}
		return labelExpression4(ctx.labelExpression4(), newEntityType, ctx.IS() != null);
	}

	/**
	 * Visits a {@code labelExpression4} for the given type of entity. The entity type and
	 * whether the expression was introduced with {@code IS} are needed for all the leaves
	 * of the label expression. They are restored afterwards, as label expressions can be
	 * nested via dynamic labels.
	 * @param ctx the label expression
	 * @param newEntityType the type of entity the labels refer to
	 * @param newContainsIs whether the expression was introduced with {@code IS}
	 * @return the label expression
	 */
	private Labels labelExpression4(Cypher25Parser.LabelExpression4Context ctx, EntityType newEntityType,
			boolean newContainsIs) {
		var previousEntityType = this.entityType;
		var previousContainsIs = this.containsIs;
		this.entityType = newEntityType;
		this.containsIs = newContainsIs;
		try {
			return visitLabelExpression4(ctx);
		}
		finally {
			this.entityType = previousEntityType;
			this.containsIs = previousContainsIs;
		}
	}

	@Override
	public Labels visitLabelExpression4(Cypher25Parser.LabelExpression4Context ctx) {
		Labels result = null;
		Token operator = null;
		boolean colon = false;
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				if (terminalNode.getSymbol().getType() == Cypher25Parser.BAR) {
					operator = terminalNode.getSymbol();
					colon = false;
				}
				else {
					colon = true;
				}
				continue;
			}
			var rhs = (Labels) visit(child);
			if (result == null) {
				result = rhs;
			}
			else if (colon) {
				result = this.factory.labelColonDisjunction(pos(operator), result, rhs, this.containsIs);
			}
			else {
				result = this.factory.labelDisjunction(pos(operator), result, rhs, this.containsIs);
			}
		}
		return result;
	}

	@Override
	public Labels visitLabelExpression3(Cypher25Parser.LabelExpression3Context ctx) {
		Labels result = null;
		Token operator = null;
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				operator = terminalNode.getSymbol();
				continue;
			}
			var rhs = (Labels) visit(child);
			if (result == null) {
				result = rhs;
			}
			else if (operator.getType() == Cypher25Parser.AMPERSAND) {
				result = this.factory.labelConjunction(pos(operator), result, rhs, this.containsIs);
			}
			else {
				result = this.factory.labelColonConjunction(pos(operator), result, rhs, this.containsIs);
			}
		}
		return result;
	}

	@Override
	public Labels visitLabelExpression2(Cypher25Parser.LabelExpression2Context ctx) {
		var result = (Labels) visit(ctx.labelExpression1());
		var negations = ctx.EXCLAMATION_MARK();
		for (int i = negations.size() - 1; i >= 0; --i) {
			result = this.factory.labelNegation(pos(negations.get(i)), result, this.containsIs);
		}
		return result;
	}

	@Override
	public Labels visitParenthesizedLabelExpression(Cypher25Parser.ParenthesizedLabelExpressionContext ctx) {
		return visitLabelExpression4(ctx.labelExpression4());
	}

	@Override
	public Labels visitAnyLabel(Cypher25Parser.AnyLabelContext ctx) {
		throw new UnsupportedOperationException("The label wildcard (%) is not supported.");
	}

	@Override
	public Labels visitDynamicLabel(Cypher25Parser.DynamicLabelContext ctx) {
		var dynamicExpression = ctx.dynamicAnyAllExpression();
		var expression = expression(dynamicExpression.expression());
		return this.factory.dynamicLabelLeaf(pos(dynamicExpression), expression, this.entityType,
				dynamicExpression.ANY() == null, this.containsIs);
	}

	@Override
	public Labels visitLabelName(Cypher25Parser.LabelNameContext ctx) {
		return this.factory.labelLeaf(pos(ctx), name(ctx.symbolicNameString()), this.entityType, this.containsIs);
	}

	// Expressions

	@Override
	public Expression visitExpression(Cypher25Parser.ExpressionContext ctx) {
		var expressions = ctx.expression11();
		var result = visitExpression11(expressions.get(0));
		for (int i = 1; i < expressions.size(); ++i) {
			result = this.factory.or(pos(ctx.OR(i - 1)), result, visitExpression11(expressions.get(i)));
		}
		return result;
	}

	@Override
	public Expression visitExpression11(Cypher25Parser.Expression11Context ctx) {
		var expressions = ctx.expression10();
		var result = visitExpression10(expressions.get(0));
		for (int i = 1; i < expressions.size(); ++i) {
			result = this.factory.xor(pos(ctx.XOR(i - 1)), result, visitExpression10(expressions.get(i)));
		}
		return result;
	}

	@Override
	public Expression visitExpression10(Cypher25Parser.Expression10Context ctx) {
		var expressions = ctx.expression9();
		var result = visitExpression9(expressions.get(0));
		for (int i = 1; i < expressions.size(); ++i) {
			result = this.factory.and(pos(ctx.AND(i - 1)), result, visitExpression9(expressions.get(i)));
		}
		return result;
	}

	@Override
	public Expression visitExpression9(Cypher25Parser.Expression9Context ctx) {
		var result = visitExpression8(ctx.expression8());
		var negations = ctx.NOT();
		for (int i = negations.size() - 1; i >= 0; --i) {
			result = this.factory.not(pos(negations.get(i)), result);
		}
		return result;
	}

	/**
	 * Implements comparison operation chaining. That is that expressions like
	 * {@code a < b < c} are interpreted as {@code a < b AND b < c}.
	 * @param ctx the context of the comparison
	 * @return a single expression or a chain of comparisons
	 */
	@Override
	public Expression visitExpression8(Cypher25Parser.Expression8Context ctx) {
		Expression lhs = null;
		Token operator = null;
		var comparisons = new ArrayList<Expression>();
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				operator = terminalNode.getSymbol();
				continue;
			}
			var rhs = visitExpression7((Cypher25Parser.Expression7Context) child);
			if (lhs != null) {
				comparisons.add(comparison(operator, lhs, rhs));
			}
			lhs = rhs;
		}
		if (comparisons.isEmpty()) {
			return lhs;
		}
		else if (comparisons.size() == 1) {
			return comparisons.get(0);
		}
		return this.factory.ands(comparisons);
	}

	private Expression comparison(Token operator, Expression lhs, Expression rhs) {
		var p = pos(operator);
		return switch (operator.getType()) {
			case Cypher25Parser.EQ -> this.factory.eq(p, lhs, rhs);
			case Cypher25Parser.NEQ -> this.factory.neq(p, lhs, rhs);
			case Cypher25Parser.INVALID_NEQ -> this.factory.neq2(p, lhs, rhs);
			case Cypher25Parser.LE -> this.factory.lte(p, lhs, rhs);
			case Cypher25Parser.GE -> this.factory.gte(p, lhs, rhs);
			case Cypher25Parser.LT -> this.factory.lt(p, lhs, rhs);
			case Cypher25Parser.GT -> this.factory.gt(p, lhs, rhs);
			default -> throw new UnsupportedOperationException();
		};
	}

	@Override
	public Expression visitExpression7(Cypher25Parser.Expression7Context ctx) {
		var lhs = visitExpression6(ctx.expression6());
		if (ctx.comparisonExpression6() == null) {
			return lhs;
		}
		return operator(ctx.comparisonExpression6()).apply(lhs);
	}

	@Override
	public UnaryOperator<Expression> visitStringAndListComparison(Cypher25Parser.StringAndListComparisonContext ctx) {
		var p = pos(ctx);
		var rhs = visitExpression6(ctx.expression6());
		if (ctx.REGEQ() != null) {
			return lhs -> this.factory.regeq(p, lhs, rhs);
		}
		else if (ctx.STARTS() != null) {
			return lhs -> this.factory.startsWith(p, lhs, rhs);
		}
		else if (ctx.ENDS() != null) {
			return lhs -> this.factory.endsWith(p, lhs, rhs);
		}
		else if (ctx.CONTAINS() != null) {
			return lhs -> this.factory.contains(p, lhs, rhs);
		}
		return lhs -> this.factory.in(p, lhs, rhs);
	}

	@Override
	public UnaryOperator<Expression> visitNullComparison(Cypher25Parser.NullComparisonContext ctx) {
		var p = pos(ctx);
		return (ctx.NOT() != null) ? lhs -> this.factory.isNotNull(p, lhs) : lhs -> this.factory.isNull(p, lhs);
	}

	@Override
	public UnaryOperator<Expression> visitTypeComparison(Cypher25Parser.TypeComparisonContext ctx) {
		throw new UnsupportedOperationException("Type predicates (IS :: TYPED) are not supported.");
	}

	@Override
	public UnaryOperator<Expression> visitNormalFormComparison(Cypher25Parser.NormalFormComparisonContext ctx) {
		throw new UnsupportedOperationException("Normalization predicates (IS NORMALIZED) are not supported.");
	}

	@Override
	public UnaryOperator<Expression> visitLabelComparison(Cypher25Parser.LabelComparisonContext ctx) {
		var p = pos(ctx);
		var labels = labelExpression4(ctx.labelExpression4(), EntityType.UNKNOWN, ctx.IS() != null);
		return lhs -> {
			var predicate = this.factory.labelExpressionPredicate(lhs, labels);
			return (ctx.NOT() != null) ? this.factory.not(p, predicate) : predicate;
		};
	}

	@Override
	public UnaryOperator<Expression> visitChronologicalComparison(Cypher25Parser.ChronologicalComparisonContext ctx) {
		var p = pos(ctx);
		var operator = chronologicalOperator(ctx.chronologicalOperator());
		var rhs = visitExpression6(ctx.expression6());
		return lhs -> {
			var result = switch (operator) {
				case IS_BEFORE -> this.factory.isBefore(p, lhs, rhs);
				case IS_AFTER -> this.factory.isAfter(p, lhs, rhs);
				case IS_SAME_INSTANT -> this.factory.isSameInstant(p, lhs, rhs);
				default -> this.factory.isSameRepresentation(p, lhs, rhs);
			};
			return (ctx.NOT() != null) ? this.factory.not(p, result) : result;
		};
	}

	private static Operator chronologicalOperator(Cypher25Parser.ChronologicalOperatorContext operator) {
		if (operator.BEFORE() != null) {
			return Operator.IS_BEFORE;
		}
		else if (operator.AFTER() != null) {
			return Operator.IS_AFTER;
		}
		else if (operator.INSTANT() != null) {
			return Operator.IS_SAME_INSTANT;
		}
		return Operator.IS_SAME_REPRESENTATION;
	}

	@Override
	public Expression visitExpression6(Cypher25Parser.Expression6Context ctx) {
		Expression result = null;
		Token operator = null;
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				operator = terminalNode.getSymbol();
				continue;
			}
			var rhs = visitExpression5((Cypher25Parser.Expression5Context) child);
			if (result == null) {
				result = rhs;
			}
			else {
				var p = pos(operator);
				result = switch (operator.getType()) {
					case Cypher25Parser.PLUS -> this.factory.plus(p, result, rhs);
					case Cypher25Parser.MINUS -> this.factory.minus(p, result, rhs);
					default -> this.factory.concatenate(p, result, rhs);
				};
			}
		}
		return result;
	}

	@Override
	public Expression visitExpression5(Cypher25Parser.Expression5Context ctx) {
		Expression result = null;
		Token operator = null;
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				operator = terminalNode.getSymbol();
				continue;
			}
			var rhs = visitExpression4((Cypher25Parser.Expression4Context) child);
			if (result == null) {
				result = rhs;
			}
			else {
				var p = pos(operator);
				result = switch (operator.getType()) {
					case Cypher25Parser.TIMES -> this.factory.multiply(p, result, rhs);
					case Cypher25Parser.DIVIDE -> this.factory.divide(p, result, rhs);
					default -> this.factory.modulo(p, result, rhs);
				};
			}
		}
		return result;
	}

	@Override
	public Expression visitExpression4(Cypher25Parser.Expression4Context ctx) {
		var expressions = ctx.expression3();
		var result = visitExpression3(expressions.get(0));
		for (int i = 1; i < expressions.size(); ++i) {
			result = this.factory.pow(pos(ctx.POW(i - 1)), result, visitExpression3(expressions.get(i)));
		}
		return result;
	}

	@Override
	public Expression visitExpression3(Cypher25Parser.Expression3Context ctx) {
		var e = visitExpression2(ctx.expression2());
		if (ctx.PLUS() != null) {
			return this.factory.unaryPlus(pos(ctx), e);
		}
		else if (ctx.MINUS() != null) {
			return this.factory.unaryMinus(pos(ctx), e);
		}
		return e;
	}

	@Override
	public Expression visitExpression2(Cypher25Parser.Expression2Context ctx) {
		var result = visitExpression1(ctx.expression1());
		for (var postFix : ctx.postFix()) {
			result = operator(postFix).apply(result);
		}
		return result;
	}

	@Override
	public UnaryOperator<Expression> visitPropertyPostfix(Cypher25Parser.PropertyPostfixContext ctx) {
		var propertyKeyName = stringPos(ctx.property().propertyKeyName().symbolicNameString());
		return subject -> this.factory.property(subject, propertyKeyName);
	}

	@Override
	public UnaryOperator<Expression> visitIndexPostfix(Cypher25Parser.IndexPostfixContext ctx) {
		var index = expression(ctx.expression());
		return subject -> this.factory.listLookup(subject, index);
	}

	@Override
	public UnaryOperator<Expression> visitRangePostfix(Cypher25Parser.RangePostfixContext ctx) {
		Expression start = visitOrNull(ctx.fromExp);
		Expression end = visitOrNull(ctx.toExp);
		return subject -> this.factory.listSlice(pos(ctx), subject, start, end);
	}

	/**
	 * In Cypher 25, the targets of {@code SET} and {@code REMOVE} items are generic
	 * expressions, the parser only makes sure that they end either in a static property
	 * ({@code n.p}) or in a dynamic property ({@code n[$p]}).
	 * @param ctx the target of a {@code SET} or {@code REMOVE} item
	 * @return {@literal true} if the target is a dynamic property
	 */
	private static boolean isDynamicProperty(Cypher25Parser.Expression2Context ctx) {
		var postFixes = ctx.postFix();
		if (postFixes.isEmpty()) {
			throw new UnsupportedOperationException();
		}
		var last = postFixes.get(postFixes.size() - 1);
		if (last instanceof Cypher25Parser.IndexPostfixContext) {
			return true;
		}
		else if (last instanceof Cypher25Parser.PropertyPostfixContext) {
			return false;
		}
		throw new UnsupportedOperationException();
	}

	@Override
	public Expression visitExpression1(Cypher25Parser.Expression1Context ctx) {
		return expression(ctx.getChild(0));
	}

	@Override
	public Expression visitNumericLiteral(Cypher25Parser.NumericLiteralContext ctx) {
		return visitNumberLiteral(ctx.numberLiteral());
	}

	@Override
	public Expression visitStringsLiteral(Cypher25Parser.StringsLiteralContext ctx) {
		return this.factory.newString(pos(ctx), pos(ctx.getStop()), visitStringLiteral(ctx.stringLiteral()));
	}

	@Override
	public Expression visitOtherLiteral(Cypher25Parser.OtherLiteralContext ctx) {
		return visitMap(ctx.map());
	}

	@Override
	public Expression visitBooleanLiteral(Cypher25Parser.BooleanLiteralContext ctx) {
		return (ctx.TRUE() != null) ? this.factory.newTrueLiteral(pos(ctx)) : this.factory.newFalseLiteral(pos(ctx));
	}

	@Override
	public Expression visitKeywordLiteral(Cypher25Parser.KeywordLiteralContext ctx) {
		var p = pos(ctx);
		if (ctx.NAN() != null) {
			return this.factory.newNaNLiteral(p);
		}
		else if (ctx.NULL() != null) {
			return this.factory.newNullLiteral(p);
		}
		return this.factory.newInfinityLiteral(p);
	}

	@Override
	public Expression visitNumberLiteral(Cypher25Parser.NumberLiteralContext ctx) {
		var p = pos(ctx);
		var negated = ctx.MINUS() != null;
		if (ctx.DECIMAL_DOUBLE() != null) {
			return this.factory.newDouble(p, (negated ? "-" : "") + ctx.DECIMAL_DOUBLE().getText());
		}
		else if (ctx.UNSIGNED_DECIMAL_INTEGER() != null) {
			return this.factory.newDecimalInteger(p, ctx.UNSIGNED_DECIMAL_INTEGER().getText(), negated);
		}
		else if (ctx.UNSIGNED_HEX_INTEGER() != null) {
			return this.factory.newHexInteger(p, ctx.UNSIGNED_HEX_INTEGER().getText(), negated);
		}
		return this.factory.newOctalInteger(p, ctx.UNSIGNED_OCTAL_INTEGER().getText(), negated);
	}

	@Override
	public Expression visitMap(Cypher25Parser.MapContext ctx) {
		var keys = visitAll(ctx.propertyKeyName(), propertyKeyName -> stringPos(propertyKeyName.symbolicNameString()));
		var values = visitAll(ctx.expression(), this::visitExpression);
		return this.factory.mapLiteral(pos(ctx), keys, values);
	}

	@Override
	public Parameter<?> visitParameter(Cypher25Parser.ParameterContext ctx) {
		var parameterName = ctx.parameterName();
		if (parameterName.symbolicNameString() != null) {
			var v = this.factory.newVariable(pos(parameterName), name(parameterName.symbolicNameString()));
			return this.factory.newParameter(pos(ctx), v);
		}
		return this.factory.newParameter(pos(ctx), parameterName.getText());
	}

	@Override
	public Expression visitCaseExpression(Cypher25Parser.CaseExpressionContext ctx) {
		var whens = new ArrayList<Expression>();
		var thens = new ArrayList<Expression>();
		for (var alternative : ctx.caseAlternative()) {
			whens.add(visitExpression(alternative.expression(0)));
			thens.add(visitExpression(alternative.expression(1)));
		}
		Expression elseExpression = visitOrNull(ctx.expression());
		return this.factory.caseExpression(pos(ctx), whens, thens, elseExpression);
	}

	@Override
	public Expression visitExtendedCaseExpression(Cypher25Parser.ExtendedCaseExpressionContext ctx) {
		var caseExpression = visitExpression(ctx.expression(0));
		var whens = new ArrayList<ExtendedWhen>();
		var thens = new ArrayList<Expression>();
		for (var alternative : ctx.extendedCaseAlternative()) {
			var operands = alternative.extendedWhen();
			for (var operand : operands) {
				whens.add((ExtendedWhen) visit(operand));
			}
			var then = visitExpression(alternative.expression());
			for (int i = 0; i < operands.size(); ++i) {
				thens.add(then);
			}
		}
		Expression elseExpression = visitOrNull(ctx.elseExp);
		return this.factory.extendedCaseExpression(pos(ctx), caseExpression, whens, thens, elseExpression);
	}

	/**
	 * Translates a simple comparison as operand of a {@code WHEN} in an extended simple
	 * {@code CASE} expression. The operand is kept in its extended form (for example
	 * {@code WHEN > 5}), as it is compared with the subject of the case expression.
	 * @param ctx the operand
	 * @return the operator and the expression of the operand
	 */
	@Override
	public ExtendedWhen visitWhenSimpleComparison(Cypher25Parser.WhenSimpleComparisonContext ctx) {
		var operator = switch (((TerminalNode) ctx.getChild(0)).getSymbol().getType()) {
			case Cypher25Parser.EQ -> Operator.EQUALITY;
			case Cypher25Parser.NEQ, Cypher25Parser.INVALID_NEQ -> Operator.INEQUALITY;
			case Cypher25Parser.LE -> Operator.LESS_THAN_OR_EQUAL_TO;
			case Cypher25Parser.GE -> Operator.GREATER_THAN_OR_EQUAL_TO;
			case Cypher25Parser.LT -> Operator.LESS_THAN;
			case Cypher25Parser.GT -> Operator.GREATER_THAN;
			default -> throw new UnsupportedOperationException();
		};
		return new ExtendedWhen(operator, visitExpression7(ctx.expression7()));
	}

	/**
	 * Translates an advanced comparison as operand of a {@code WHEN} in an extended
	 * simple {@code CASE} expression, see
	 * {@link #visitWhenSimpleComparison(Cypher25Parser.WhenSimpleComparisonContext)}.
	 * @param ctx the operand
	 * @return the operator and the expression of the operand
	 */
	@Override
	public ExtendedWhen visitWhenAdvancedComparison(Cypher25Parser.WhenAdvancedComparisonContext ctx) {
		var comparison = ctx.comparisonExpression6();
		if (comparison instanceof Cypher25Parser.StringAndListComparisonContext stringAndList) {
			Operator operator;
			if (stringAndList.REGEQ() != null) {
				operator = Operator.MATCHES;
			}
			else if (stringAndList.STARTS() != null) {
				operator = Operator.STARTS_WITH;
			}
			else if (stringAndList.ENDS() != null) {
				operator = Operator.ENDS_WITH;
			}
			else if (stringAndList.CONTAINS() != null) {
				operator = Operator.CONTAINS;
			}
			else {
				operator = Operator.IN;
			}
			return new ExtendedWhen(operator, visitExpression6(stringAndList.expression6()));
		}
		else if (comparison instanceof Cypher25Parser.NullComparisonContext nullComparison) {
			return new ExtendedWhen((nullComparison.NOT() != null) ? Operator.IS_NOT_NULL : Operator.IS_NULL, null);
		}
		else if (comparison instanceof Cypher25Parser.ChronologicalComparisonContext chronologicalComparison) {
			if (chronologicalComparison.NOT() != null) {
				throw new UnsupportedOperationException(
						"Negated temporal comparisons (IS NOT BEFORE, IS NOT AFTER, IS NOT SAME INSTANT, IS NOT SAME REPRESENTATION) are not supported as operands of an extended WHEN.");
			}
			return new ExtendedWhen(chronologicalOperator(chronologicalComparison.chronologicalOperator()),
					visitExpression6(chronologicalComparison.expression6()));
		}
		else if (comparison instanceof Cypher25Parser.LabelComparisonContext) {
			throw new UnsupportedOperationException(
					"Label expressions are not supported as operands of an extended WHEN.");
		}
		else if (comparison instanceof Cypher25Parser.TypeComparisonContext) {
			throw new UnsupportedOperationException(
					"Type predicates are not supported as operands of an extended WHEN.");
		}
		else if (comparison instanceof Cypher25Parser.NormalFormComparisonContext) {
			throw new UnsupportedOperationException(
					"Normalization predicates are not supported as operands of an extended WHEN.");
		}
		throw new UnsupportedOperationException();
	}

	@Override
	public ExtendedWhen visitWhenEquals(Cypher25Parser.WhenEqualsContext ctx) {
		return new ExtendedWhen(null, visitExpression(ctx.expression()));
	}

	@Override
	public Expression visitCountStar(Cypher25Parser.CountStarContext ctx) {
		return this.factory.newCountStar(pos(ctx));
	}

	@Override
	public Expression visitExistsExpression(Cypher25Parser.ExistsExpressionContext ctx) {
		if (ctx.queryWithLocalDefinitions() != null) {
			return this.factory.existsExpression(pos(ctx), null,
					visitQueryWithLocalDefinitions(ctx.queryWithLocalDefinitions()), null);
		}
		requireNoMatchMode(ctx.matchMode());
		return this.factory.existsExpression(pos(ctx), visitPatternList(ctx.patternList()), null,
				visitOrNull(ctx.whereClause()));
	}

	@Override
	public Expression visitCountExpression(Cypher25Parser.CountExpressionContext ctx) {
		if (ctx.queryWithLocalDefinitions() != null) {
			return this.factory.countExpression(pos(ctx), null,
					visitQueryWithLocalDefinitions(ctx.queryWithLocalDefinitions()), null);
		}
		requireNoMatchMode(ctx.matchMode());
		return this.factory.countExpression(pos(ctx), visitPatternList(ctx.patternList()), null,
				visitOrNull(ctx.whereClause()));
	}

	@Override
	public Expression visitCollectExpression(Cypher25Parser.CollectExpressionContext ctx) {
		return this.factory.collectExpression(pos(ctx),
				visitQueryWithLocalDefinitions(ctx.queryWithLocalDefinitions()));
	}

	@Override
	public Expression visitMapProjection(Cypher25Parser.MapProjectionContext ctx) {
		var v = visitVariable(ctx.variable());
		var items = visitAll(ctx.mapProjectionElement(), this::visitMapProjectionElement);
		return this.factory.mapProjection(pos(ctx), v, items);
	}

	@Override
	public Expression visitMapProjectionElement(Cypher25Parser.MapProjectionElementContext ctx) {
		if (ctx.COLON() != null) {
			var key = stringPos(ctx.propertyKeyName().symbolicNameString());
			return this.factory.mapProjectionLiteralEntry(key, visitExpression(ctx.expression()));
		}
		else if (ctx.property() != null) {
			return this.factory.mapProjectionProperty(stringPos(ctx.property().propertyKeyName().symbolicNameString()));
		}
		else if (ctx.variable() != null) {
			return this.factory.mapProjectionVariable(visitVariable(ctx.variable()));
		}
		return this.factory.mapProjectionAll(pos(ctx));
	}

	@Override
	public Expression visitListComprehension(Cypher25Parser.ListComprehensionContext ctx) {
		var v = visitVariable(ctx.variable());
		var list = visitExpression(ctx.expression(0));
		Expression where = visitOrNull(ctx.whereExp);
		Expression projection = visitOrNull(ctx.barExp);
		return this.factory.listComprehension(pos(ctx), v, list, where, projection);
	}

	@Override
	public Expression visitListLiteral(Cypher25Parser.ListLiteralContext ctx) {
		return this.factory.listLiteral(pos(ctx), visitAll(ctx.expression(), this::visitExpression));
	}

	@Override
	public Expression visitPatternComprehension(Cypher25Parser.PatternComprehensionContext ctx) {
		var v = (ctx.variable() != null) ? visitVariable(ctx.variable()) : null;
		var pattern = visitPathPatternNonEmpty(ctx.pathPatternNonEmpty());
		Expression where = visitOrNull(ctx.whereExp);
		var projection = visitExpression(ctx.barExp);
		return this.factory.patternComprehension(pos(ctx), pos(ctx.pathPatternNonEmpty()), v, pattern, where,
				projection);
	}

	@Override
	public Expression visitReduceExpression(Cypher25Parser.ReduceExpressionContext ctx) {
		var accumulator = visitVariable(ctx.variable(0));
		var initialValue = visitExpression(ctx.expression(0));
		var v = visitVariable(ctx.variable(1));
		var list = visitExpression(ctx.expression(1));
		var innerExpression = visitExpression(ctx.expression(2));
		return this.factory.reduceExpression(pos(ctx), accumulator, initialValue, v, list, innerExpression);
	}

	@Override
	public Expression visitListItemsPredicate(Cypher25Parser.ListItemsPredicateContext ctx) {
		var p = pos(ctx);
		var v = visitVariable(ctx.variable());
		var list = visitExpression(ctx.inExp);
		Expression where = visitOrNull(ctx.whereExp);
		if (ctx.ALL() != null) {
			return this.factory.allExpression(p, v, list, where);
		}
		else if (ctx.ANY() != null) {
			return this.factory.anyExpression(p, v, list, where);
		}
		else if (ctx.NONE() != null) {
			return this.factory.noneExpression(p, v, list, where);
		}
		return this.factory.singleExpression(p, v, list, where);
	}

	@Override
	public Expression visitNormalizeFunction(Cypher25Parser.NormalizeFunctionContext ctx) {
		throw new UnsupportedOperationException("The normalize() function is not supported.");
	}

	@Override
	public Expression visitTrimFunction(Cypher25Parser.TrimFunctionContext ctx) {
		TrimSpecification trimSpecification;
		if (ctx.LEADING() != null) {
			trimSpecification = TrimSpecification.LEADING;
		}
		else if (ctx.TRAILING() != null) {
			trimSpecification = TrimSpecification.TRAILING;
		}
		else {
			trimSpecification = TrimSpecification.BOTH;
		}
		Expression trimCharacterString = visitOrNull(ctx.trimCharacterString);
		var trimSource = visitExpression(ctx.trimSource);
		return this.factory.trimFunction(pos(ctx), trimSpecification, trimCharacterString, trimSource);
	}

	@Override
	public Expression visitPatternExpression(Cypher25Parser.PatternExpressionContext ctx) {
		return this.factory.patternExpression(pos(ctx), visitPathPatternNonEmpty(ctx.pathPatternNonEmpty()));
	}

	@Override
	public Expression visitShortestPathExpression(Cypher25Parser.ShortestPathExpressionContext ctx) {
		return this.factory.patternExpression(pos(ctx), visitShortestPathPattern(ctx.shortestPathPattern()));
	}

	@Override
	public Expression visitParenthesizedExpression(Cypher25Parser.ParenthesizedExpressionContext ctx) {
		return visitExpression(ctx.expression());
	}

	@Override
	public Expression visitFunctionInvocation(Cypher25Parser.FunctionInvocationContext ctx) {
		var functionName = ctx.functionName();
		var namespace = visitNamespace(functionName.namespace());
		var name = name(functionName.symbolicNameString());
		var arguments = visitAll(ctx.functionArgument(), this::visitFunctionArgument);
		return this.factory.functionInvocation(pos(ctx), pos(functionName.symbolicNameString()), namespace, name,
				ctx.DISTINCT() != null, arguments, false);
	}

	@Override
	public Expression visitFunctionArgument(Cypher25Parser.FunctionArgumentContext ctx) {
		return visitExpression(ctx.expression());
	}

	@Override
	public List<String> visitNamespace(Cypher25Parser.NamespaceContext ctx) {
		return visitAll(ctx.symbolicNameString(), CypherDslParseTreeWalker::name);
	}

	@Override
	public Expression visitVariable(Cypher25Parser.VariableContext ctx) {
		return this.factory.newVariable(pos(ctx), name(ctx));
	}

	// Names and literals

	@Override
	public StringPos visitSymbolicNameString(Cypher25Parser.SymbolicNameStringContext ctx) {
		return stringPos(ctx);
	}

	@Override
	public String visitStringLiteral(Cypher25Parser.StringLiteralContext ctx) {
		var text = ctx.getText();
		return unescapeString(text.substring(1, text.length() - 1));
	}

	private static StringPos stringPos(ParserRuleContext ctx) {
		return new StringPos(name(ctx), pos(ctx));
	}

	/**
	 * Extracts a name from any of the symbolic name rules, removing the backticks from
	 * escaped names.
	 * @param ctx the context containing the name
	 * @return the name
	 */
	static String name(ParserRuleContext ctx) {
		var text = ctx.getText();
		if (text.length() >= 2 && text.charAt(0) == '`' && text.charAt(text.length() - 1) == '`') {
			return text.substring(1, text.length() - 1).replace("``", "`");
		}
		return text;
	}

	/**
	 * Processes the escape sequences supported by Cypher. Unknown escape sequences are
	 * kept as they are.
	 * @param value the string literal without quotes
	 * @return the string with all escape sequences resolved
	 */
	static String unescapeString(String value) {
		if (value.indexOf('\\') < 0) {
			return value;
		}
		var result = new StringBuilder(value.length());
		for (int i = 0; i < value.length(); ++i) {
			char c = value.charAt(i);
			if (c != '\\' || i + 1 >= value.length()) {
				result.append(c);
				continue;
			}
			char next = value.charAt(++i);
			switch (next) {
				case '\\', '\'', '"' -> result.append(next);
				case 'b' -> result.append('\b');
				case 'f' -> result.append('\f');
				case 'n' -> result.append('\n');
				case 'r' -> result.append('\r');
				case 't' -> result.append('\t');
				case 'u', 'U' -> {
					if (i + 4 < value.length() && isHex(value, i + 1, i + 5)) {
						result.append((char) Integer.parseInt(value.substring(i + 1, i + 5), 16));
						i += 4;
					}
					else {
						result.append(c).append(next);
					}
				}
				default -> result.append(c).append(next);
			}
		}
		return result.toString();
	}

	private static boolean isHex(String value, int start, int end) {
		for (int i = start; i < end; ++i) {
			if (Character.digit(value.charAt(i), 16) < 0) {
				return false;
			}
		}
		return true;
	}

	// Helpers for visiting

	private Expression expression(ParseTree tree) {
		return (Expression) visit(tree);
	}

	@SuppressWarnings("unchecked")
	private UnaryOperator<Expression> operator(ParseTree tree) {
		return (UnaryOperator<Expression>) visit(tree);
	}

	/**
	 * Visits an optional part of the parse tree.
	 * @param tree the optional part, might be {@literal null}
	 * @param <T> the expected result of visiting the tree
	 * @return the result of visiting the tree or {@literal null} if there is no tree
	 */
	@SuppressWarnings("unchecked")
	private <T> T visitOrNull(ParseTree tree) {
		return (tree != null) ? (T) visit(tree) : null;
	}

	/**
	 * Visits all trees in order.
	 * @param trees the trees to visit
	 * @param visitor the visitor to apply to each tree
	 * @param <C> the type of the trees
	 * @param <R> the type of the results
	 * @return a mutable list of results
	 */
	private static <C, R> List<R> visitAll(List<C> trees, Function<? super C, ? extends R> visitor) {
		var result = new ArrayList<R>(trees.size());
		for (var tree : trees) {
			result.add(visitor.apply(tree));
		}
		return result;
	}

	// Positions

	private static InputPosition pos(ParseTree tree) {
		if (tree instanceof ParserRuleContext ctx) {
			return pos(ctx.getStart());
		}
		else if (tree instanceof TerminalNode terminalNode) {
			return pos(terminalNode.getSymbol());
		}
		return null;
	}

	private static InputPosition posOrNull(ParseTree tree) {
		return (tree != null) ? pos(tree) : null;
	}

	private static InputPosition posOrNull(Token token) {
		return (token != null) ? pos(token) : null;
	}

	private static InputPosition pos(Token token) {
		if (token == null) {
			return null;
		}
		return new InputPosition(token.getStartIndex(), token.getLine(), token.getCharPositionInLine() + 1);
	}

	/**
	 * Static and dynamic labels for {@code SET} and {@code REMOVE}.
	 */
	private static final class NodeLabels {

		private final List<StringPos> staticLabels = new ArrayList<>();

		private final List<Expression> dynamicLabels = new ArrayList<>();

	}

}
