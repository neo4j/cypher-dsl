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
import java.util.Locale;

import org.antlr.v4.runtime.ParserRuleContext;
import org.antlr.v4.runtime.Token;
import org.antlr.v4.runtime.tree.ParseTree;
import org.antlr.v4.runtime.tree.TerminalNode;
import org.apiguardian.api.API;
import org.neo4j.cypher.internal.parser.v25.Cypher25Parser;
import org.neo4j.cypherdsl.core.Expression;
import org.neo4j.cypherdsl.core.Hint;
import org.neo4j.cypherdsl.core.Labels;
import org.neo4j.cypherdsl.core.Parameter;
import org.neo4j.cypherdsl.core.PatternElement;
import org.neo4j.cypherdsl.core.PatternSelector;
import org.neo4j.cypherdsl.core.Property;
import org.neo4j.cypherdsl.core.QuantifiedPathPattern;
import org.neo4j.cypherdsl.core.SortItem;
import org.neo4j.cypherdsl.core.Statement;
import org.neo4j.cypherdsl.core.Where;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.HintIndexType;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.MergeActionType;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.StringPos;
import org.neo4j.cypherdsl.parser.CypherDslASTFactory.TrimSpecification;

import static org.apiguardian.api.API.Status.INTERNAL;

/**
 * Walks the parse tree created by Neo4j's ANTLR based Cypher 5 parser and drives the
 * {@link CypherDslASTFactory}. The order in which the factory is called mirrors the order
 * in which Neo4j's former JavaCC based parser called it, so that all callbacks configured
 * via {@link Options} are invoked in a stable order.
 *
 * @author Michael J. Simons
 * @since 2026.0.0
 */
@API(status = INTERNAL, since = "2026.0.0")
final class CypherDslParseTreeWalker {

	private final CypherDslASTFactory factory;

	CypherDslParseTreeWalker(CypherDslASTFactory factory) {
		this.factory = factory;
	}

	// Statements and clauses

	Statement statement(Cypher25Parser.StatementContext ctx) {
		if (ctx.command() != null) {
			throw new UnsupportedOperationException(UnsupportedASTFactoryOperations.UNSUPPORTED_COMMAND);
		}
		return queryWithLocalDefinitions(ctx.queryWithLocalDefinitions());
	}

	private Statement queryWithLocalDefinitions(Cypher25Parser.QueryWithLocalDefinitionsContext ctx) {
		if (!ctx.localDefinition().isEmpty()) {
			throw new UnsupportedOperationException("Local procedure or function definitions are not supported.");
		}
		var nextStatement = ctx.nextStatement();
		if (!nextStatement.NEXT().isEmpty()) {
			throw new UnsupportedOperationException("Sequential queries combined with NEXT are not supported.");
		}
		return regularQuery(nextStatement.regularQuery(0));
	}

	private Statement regularQuery(Cypher25Parser.RegularQueryContext ctx) {
		if (ctx.when() != null) {
			throw new UnsupportedOperationException("Conditional queries (WHEN ... THEN ... ELSE) are not supported.");
		}
		return union(ctx.union());
	}

	private Statement union(Cypher25Parser.UnionContext ctx) {
		Statement result = null;
		InputPosition unionPosition = null;
		boolean all = false;
		for (var child : ctx.children) {
			if (child instanceof Cypher25Parser.SingleQueryContext singleQuery) {
				var rhs = singleQuery(singleQuery);
				result = (result != null) ? this.factory.newUnion(unionPosition, result, rhs, all) : rhs;
			}
			else if (child instanceof TerminalNode terminalNode) {
				switch (terminalNode.getSymbol().getType()) {
					case Cypher25Parser.UNION -> {
						unionPosition = pos(terminalNode.getSymbol());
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

	private Statement singleQuery(Cypher25Parser.SingleQueryContext ctx) {
		if (ctx.queryWithLocalDefinitions() != null) {
			throw new UnsupportedOperationException("Nested query blocks ({ ... }) are not supported.");
		}
		return this.factory.newSingleQuery(pos(ctx), clauses(ctx.clause()));
	}

	private List<ClauseOrReturnFactory> clauses(List<Cypher25Parser.ClauseContext> ctx) {
		var result = new ArrayList<ClauseOrReturnFactory>(ctx.size());
		for (var clause : ctx) {
			result.add(clause(clause));
		}
		return result;
	}

	ClauseOrReturnFactory clause(Cypher25Parser.ClauseContext ctx) {
		var child = ctx.getChild(0);
		if (child instanceof Cypher25Parser.UseClauseContext useClause) {
			return useClause(useClause);
		}
		else if (child instanceof Cypher25Parser.FinishClauseContext finishClause) {
			return this.factory.newFinishClause(pos(finishClause));
		}
		else if (child instanceof Cypher25Parser.ReturnClauseContext returnClause) {
			return returnBody(returnClause.returnBody());
		}
		else if (child instanceof Cypher25Parser.CreateClauseContext createClause) {
			return this.factory.createClause(pos(createClause), patternList(createClause.patternList()));
		}
		else if (child instanceof Cypher25Parser.InsertClauseContext insertClause) {
			return this.factory.insertClause(pos(insertClause), List.of());
		}
		else if (child instanceof Cypher25Parser.DeleteClauseContext deleteClause) {
			return deleteClause(deleteClause);
		}
		else if (child instanceof Cypher25Parser.SetClauseContext setClause) {
			return setClause(setClause);
		}
		else if (child instanceof Cypher25Parser.RemoveClauseContext removeClause) {
			return removeClause(removeClause);
		}
		else if (child instanceof Cypher25Parser.MatchClauseContext matchClause) {
			return matchClause(matchClause);
		}
		else if (child instanceof Cypher25Parser.MergeClauseContext mergeClause) {
			return mergeClause(mergeClause);
		}
		else if (child instanceof Cypher25Parser.WithClauseContext withClause) {
			return withClause(withClause);
		}
		else if (child instanceof Cypher25Parser.UnwindClauseContext unwindClause) {
			return this.factory.unwindClause(pos(unwindClause), expression(unwindClause.expression()),
					variable(unwindClause.variable()));
		}
		else if (child instanceof Cypher25Parser.CallClauseContext callClause) {
			return callClause(callClause);
		}
		else if (child instanceof Cypher25Parser.SubqueryClauseContext subqueryClause) {
			return subqueryClause(subqueryClause);
		}
		else if (child instanceof Cypher25Parser.LoadCSVClauseContext loadCSVClause) {
			return loadCSVClause(loadCSVClause);
		}
		else if (child instanceof Cypher25Parser.ForeachClauseContext foreachClause) {
			return foreachClause(foreachClause);
		}
		else if (child instanceof Cypher25Parser.OrderBySkipLimitClauseContext orderBySkipLimitClause) {
			return orderBySkipLimitClause(orderBySkipLimitClause);
		}
		else if (child instanceof Cypher25Parser.FilterClauseContext) {
			throw new UnsupportedOperationException("The FILTER clause is not supported.");
		}
		else if (child instanceof Cypher25Parser.LetClauseContext) {
			throw new UnsupportedOperationException("The LET clause is not supported.");
		}
		else if (child instanceof Cypher25Parser.ForListClauseContext) {
			throw new UnsupportedOperationException("The FOR clause is not supported.");
		}
		throw new UnsupportedOperationException();
	}

	private ClauseOrReturnFactory useClause(Cypher25Parser.UseClauseContext ctx) {
		var graphReference = ctx.graphReference();
		while (graphReference.graphReference() != null) {
			graphReference = graphReference.graphReference();
		}
		if (graphReference.functionInvocation() != null) {
			return this.factory.functionUseClause(pos(ctx), functionInvocation(graphReference.functionInvocation()));
		}
		return this.factory.directUseClause(pos(ctx), null);
	}

	private ClauseOrReturnFactory returnBody(Cypher25Parser.ReturnBodyContext ctx) {
		var distinct = ctx.DISTINCT() != null;
		var returnItems = returnItems(ctx.returnItems());
		var orderBy = (ctx.orderBy() != null) ? orderBy(ctx.orderBy()) : new ArrayList<SortItem>();
		var skip = (ctx.skip() != null) ? expression(ctx.skip().expression()) : null;
		var limit = (ctx.limit() != null) ? expression(ctx.limit().expression()) : null;
		return this.factory.newReturnClause(pos(ctx), distinct, returnItems, orderBy, posOrNull(ctx.orderBy()), skip,
				posOrNull(ctx.skip()), limit, posOrNull(ctx.limit()));
	}

	private List<ClauseOrReturnFactory.ReturnExpressionFactory> returnItems(Cypher25Parser.ReturnItemsContext ctx) {
		var items = new ArrayList<ClauseOrReturnFactory.ReturnExpressionFactory>();
		for (var item : ctx.returnItem()) {
			var e = expression(item.expression());
			if (item.variable() != null) {
				items.add(this.factory.newReturnItem(pos(item), e, variable(item.variable())));
			}
			else {
				items.add(this.factory.newReturnItem(pos(item), e, item.expression().getStart().getStartIndex(),
						item.expression().getStop().getStopIndex()));
			}
		}
		return this.factory.newReturnItems(pos(ctx), ctx.TIMES() != null, items);
	}

	private List<SortItem> orderBy(Cypher25Parser.OrderByContext ctx) {
		var result = new ArrayList<SortItem>();
		for (var orderItem : ctx.orderItem()) {
			var e = expression(orderItem.expression());
			result.add((orderItem.descToken() != null) ? this.factory.orderDesc(pos(orderItem), e)
					: this.factory.orderAsc(pos(orderItem), e));
		}
		return result;
	}

	private ClauseOrReturnFactory orderBySkipLimitClause(Cypher25Parser.OrderBySkipLimitClauseContext ctx) {
		var orderBy = (ctx.orderBy() != null) ? orderBy(ctx.orderBy()) : new ArrayList<SortItem>();
		var skip = (ctx.skip() != null) ? expression(ctx.skip().expression()) : null;
		var limit = (ctx.limit() != null) ? expression(ctx.limit().expression()) : null;
		return this.factory.orderBySkipLimitClause(pos(ctx), orderBy, posOrNull(ctx.orderBy()), skip,
				posOrNull(ctx.skip()), limit, posOrNull(ctx.limit()));
	}

	private Where whereClause(Cypher25Parser.WhereClauseContext ctx) {
		if (ctx == null) {
			return null;
		}
		return this.factory.whereClause(pos(ctx), expression(ctx.expression()));
	}

	private ClauseOrReturnFactory withClause(Cypher25Parser.WithClauseContext ctx) {
		var returnClause = returnBody(ctx.returnBody());
		return this.factory.withClause(pos(ctx), returnClause, whereClause(ctx.whereClause()));
	}

	private ClauseOrReturnFactory deleteClause(Cypher25Parser.DeleteClauseContext ctx) {
		var expressions = new ArrayList<Expression>();
		for (var expression : ctx.expression()) {
			expressions.add(expression(expression));
		}
		return this.factory.deleteClause(pos(ctx), ctx.DETACH() != null, expressions);
	}

	private ClauseOrReturnFactory setClause(Cypher25Parser.SetClauseContext ctx) {
		var items = new ArrayList<Expression>();
		for (var setItem : ctx.setItem()) {
			items.add(setItem(setItem));
		}
		return this.factory.setClause(pos(ctx), items);
	}

	private Expression setItem(Cypher25Parser.SetItemContext ctx) {
		if (ctx instanceof Cypher25Parser.SetPropContext setProp) {
			var target = expression2(setProp.expression2());
			var value = expression(setProp.expression());
			return isDynamicProperty(setProp.expression2()) ? this.factory.setDynamicProperty(target, value)
					: this.factory.setProperty((Property) target, value);
		}
		else if (ctx instanceof Cypher25Parser.SetPropsContext setProps) {
			var v = variable(setProps.variable());
			return this.factory.setVariable(v, expression(setProps.expression()));
		}
		else if (ctx instanceof Cypher25Parser.AddPropContext addProp) {
			var v = variable(addProp.variable());
			return this.factory.addAndSetVariable(v, expression(addProp.expression()));
		}
		else if (ctx instanceof Cypher25Parser.SetLabelsContext setLabels) {
			var v = variable(setLabels.variable());
			var labels = new NodeLabels();
			collectNodeLabels(setLabels.nodeLabels(), labels);
			return this.factory.setLabels(v, labels.staticLabels, labels.dynamicLabels, false);
		}
		else if (ctx instanceof Cypher25Parser.SetLabelsIsContext setLabelsIs) {
			var v = variable(setLabelsIs.variable());
			var labels = new NodeLabels();
			collectNodeLabels(setLabelsIs.nodeLabelsIs(), labels);
			return this.factory.setLabels(v, labels.staticLabels, labels.dynamicLabels, true);
		}
		throw new UnsupportedOperationException();
	}

	private ClauseOrReturnFactory removeClause(Cypher25Parser.RemoveClauseContext ctx) {
		var items = new ArrayList<Expression>();
		for (var removeItem : ctx.removeItem()) {
			items.add(removeItem(removeItem));
		}
		return this.factory.removeClause(pos(ctx), items);
	}

	private Expression removeItem(Cypher25Parser.RemoveItemContext ctx) {
		if (ctx instanceof Cypher25Parser.RemovePropContext removeProp) {
			var target = expression2(removeProp.expression2());
			return isDynamicProperty(removeProp.expression2()) ? this.factory.removeDynamicProperty(target)
					: this.factory.removeProperty((Property) target);
		}
		else if (ctx instanceof Cypher25Parser.RemoveLabelsContext removeLabels) {
			var v = variable(removeLabels.variable());
			var labels = new NodeLabels();
			collectNodeLabels(removeLabels.nodeLabels(), labels);
			return this.factory.removeLabels(v, labels.staticLabels, labels.dynamicLabels, false);
		}
		else if (ctx instanceof Cypher25Parser.RemoveLabelsIsContext removeLabelsIs) {
			var v = variable(removeLabelsIs.variable());
			var labels = new NodeLabels();
			collectNodeLabels(removeLabelsIs.nodeLabelsIs(), labels);
			return this.factory.removeLabels(v, labels.staticLabels, labels.dynamicLabels, true);
		}
		throw new UnsupportedOperationException();
	}

	private void collectNodeLabels(ParserRuleContext ctx, NodeLabels target) {
		for (var child : ctx.children) {
			if (child instanceof Cypher25Parser.SymbolicNameStringContext symbolicNameString) {
				target.staticLabels.add(stringPos(symbolicNameString));
			}
			else if (child instanceof Cypher25Parser.DynamicExpressionContext dynamicExpression) {
				target.dynamicLabels.add(expression(dynamicExpression.expression()));
			}
			else if (child instanceof Cypher25Parser.LabelTypeContext labelType) {
				target.staticLabels.add(stringPos(labelType.symbolicNameString()));
			}
			else if (child instanceof Cypher25Parser.DynamicLabelTypeContext dynamicLabelType) {
				target.dynamicLabels.add(expression(dynamicLabelType.dynamicExpression().expression()));
			}
		}
	}

	private ClauseOrReturnFactory matchClause(Cypher25Parser.MatchClauseContext ctx) {
		var matchMode = matchMode(ctx.matchMode());
		var patterns = patternList(ctx.patternList());
		List<Hint> hints = null;
		for (var hint : ctx.hint()) {
			if (hints == null) {
				hints = new ArrayList<>();
			}
			hints.add(hint(hint));
		}
		return this.factory.matchClause(pos(ctx), ctx.OPTIONAL() != null, matchMode, patterns, pos(ctx.patternList()),
				hints, whereClause(ctx.whereClause()));
	}

	private Object matchMode(Cypher25Parser.MatchModeContext ctx) {
		if (ctx == null) {
			return null;
		}
		return (ctx.REPEATABLE() != null) ? this.factory.repeatableElements(pos(ctx))
				: this.factory.differentRelationships(pos(ctx));
	}

	private Hint hint(Cypher25Parser.HintContext ctx) {
		if (ctx.JOIN() != null) {
			var variables = new ArrayList<Expression>();
			for (var name : ctx.nonEmptyNameList().symbolicNameString()) {
				variables.add(this.factory.newVariable(pos(name), name(name)));
			}
			return this.factory.usingJoin(pos(ctx), variables);
		}
		else if (ctx.SCAN() != null) {
			var v = variable(ctx.variable());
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
			var v = variable(ctx.variable());
			var properties = new ArrayList<String>();
			for (var name : ctx.nonEmptyNameList().symbolicNameString()) {
				properties.add(name(name));
			}
			return this.factory.usingIndexHint(pos(ctx), v, name(ctx.labelOrRelType().symbolicNameString()), properties,
					ctx.SEEK() != null, indexType);
		}
		throw new UnsupportedOperationException();
	}

	private ClauseOrReturnFactory mergeClause(Cypher25Parser.MergeClauseContext ctx) {
		var pattern = pattern(ctx.pattern());
		var setClauses = new ArrayList<ClauseOrReturnFactory>();
		var actionTypes = new ArrayList<MergeActionType>();
		var positions = new ArrayList<InputPosition>();
		for (var mergeAction : ctx.mergeAction()) {
			setClauses.add(setClause(mergeAction.setClause()));
			actionTypes.add((mergeAction.MATCH() != null) ? MergeActionType.OnMatch : MergeActionType.OnCreate);
			positions.add(pos(mergeAction));
		}
		return this.factory.mergeClause(pos(ctx), pattern, setClauses, actionTypes, positions);
	}

	private ClauseOrReturnFactory callClause(Cypher25Parser.CallClauseContext ctx) {
		var procedureName = ctx.procedureName();
		var namespace = namespace(procedureName.namespace());
		var name = name(procedureName.symbolicNameString());
		List<Expression> arguments = null;
		if (ctx.LPAREN() != null) {
			arguments = new ArrayList<>();
			for (var argument : ctx.procedureArgument()) {
				arguments.add(expression(argument.expression()));
			}
		}
		List<Expression> resultItems = null;
		if (ctx.YIELD() != null && ctx.TIMES() == null) {
			resultItems = new ArrayList<>();
			for (var resultItem : ctx.procedureResultItem()) {
				var alias = (resultItem.yieldItemAlias != null) ? variable(resultItem.yieldItemAlias) : null;
				resultItems.add(this.factory.callResultItem(pos(resultItem), name(resultItem.yieldItemName), alias));
			}
		}
		var where = whereClause(ctx.whereClause());
		return this.factory.callClause(pos(ctx), pos(procedureName), pos(procedureName.symbolicNameString()),
				posOrNull(ctx.YIELD()), namespace, name, arguments, ctx.TIMES() != null, resultItems, where,
				ctx.OPTIONAL() != null);
	}

	private ClauseOrReturnFactory subqueryClause(Cypher25Parser.SubqueryClauseContext ctx) {
		var scope = ctx.subqueryScope();
		var hasScope = scope != null;
		var importingAll = hasScope && scope.TIMES() != null;
		var variables = new ArrayList<Expression>();
		if (hasScope) {
			for (var variable : scope.variable()) {
				variables.add(variable(variable));
			}
		}
		var subquery = queryWithLocalDefinitions(ctx.queryWithLocalDefinitions());
		Object inTransactions = null;
		if (ctx.subqueryInTransactionsParameters() != null) {
			inTransactions = subqueryInTransactionsParameters(ctx.subqueryInTransactionsParameters());
		}
		return this.factory.subqueryClause(pos(ctx), subquery, inTransactions, importingAll, hasScope, variables,
				ctx.OPTIONAL() != null);
	}

	private Object subqueryInTransactionsParameters(Cypher25Parser.SubqueryInTransactionsParametersContext ctx) {
		Object concurrencyParameters = null;
		if (ctx.CONCURRENT() != null) {
			var concurrency = (ctx.expression() != null) ? expression(ctx.expression()) : null;
			concurrencyParameters = this.factory.subqueryInTransactionsConcurrencyParameters(pos(ctx), concurrency);
		}
		Object batchParameters = null;
		Object errorParameters = null;
		Object reportParameters = null;
		for (var child : ctx.children) {
			if (child instanceof Cypher25Parser.SubqueryInTransactionsBatchParametersContext batch) {
				batchParameters = this.factory.subqueryInTransactionsBatchParameters(pos(batch),
						expression(batch.expression()));
			}
			else if (child instanceof Cypher25Parser.SubqueryInTransactionsErrorParametersContext error) {
				errorParameters = this.factory.subqueryInTransactionsErrorParameters(pos(error), null);
			}
			else if (child instanceof Cypher25Parser.SubqueryInTransactionsReportParametersContext report) {
				reportParameters = this.factory.subqueryInTransactionsReportParameters(pos(report),
						variable(report.variable()));
			}
		}
		return this.factory.subqueryInTransactionsParams(pos(ctx), batchParameters, concurrencyParameters,
				errorParameters, reportParameters);
	}

	private ClauseOrReturnFactory loadCSVClause(Cypher25Parser.LoadCSVClauseContext ctx) {
		var source = expression(ctx.expression());
		var v = variable(ctx.variable());
		var fieldTerminator = (ctx.stringLiteral() != null) ? stringLiteralValue(ctx.stringLiteral()) : null;
		return this.factory.loadCsvClause(pos(ctx), ctx.HEADERS() != null, source, v, fieldTerminator);
	}

	private ClauseOrReturnFactory foreachClause(Cypher25Parser.ForeachClauseContext ctx) {
		var v = variable(ctx.variable());
		var list = expression(ctx.expression());
		return this.factory.foreachClause(pos(ctx), v, list, clauses(ctx.clause()));
	}

	// Patterns

	private List<PatternElement> patternList(Cypher25Parser.PatternListContext ctx) {
		var result = new ArrayList<PatternElement>();
		for (var pattern : ctx.pattern()) {
			result.add(pattern(pattern));
		}
		return result;
	}

	PatternElement pattern(Cypher25Parser.PatternContext ctx) {
		var v = (ctx.variable() != null) ? variable(ctx.variable()) : null;
		var selector = (ctx.pathPatternPrefix() != null) ? selector(ctx.pathPatternPrefix()) : null;
		var pattern = anonymousPattern(ctx.anonymousPattern());
		if (v != null) {
			pattern = this.factory.namedPattern(v, pattern);
		}
		if (selector != null) {
			pattern = this.factory.patternWithSelector(selector, pattern);
		}
		return pattern;
	}

	private PatternSelector selector(Cypher25Parser.PathPatternPrefixContext ctx) {
		var p = pos(ctx);
		if (ctx instanceof Cypher25Parser.AnyShortestPathContext anyShortestPath) {
			requireNoPathMode(anyShortestPath.pathMode());
			var k = nonNegativeInteger(anyShortestPath.nonNegativeIntegerSpecification());
			return this.factory.anyShortestPathSelector((k != null) ? k.getText() : null, posOrNull(k), p);
		}
		else if (ctx instanceof Cypher25Parser.AllShortestPathContext allShortestPath) {
			requireNoPathMode(allShortestPath.pathMode());
			return this.factory.allShortestPathSelector(p);
		}
		else if (ctx instanceof Cypher25Parser.AnyPathContext anyPath) {
			requireNoPathMode(anyPath.pathMode());
			var k = nonNegativeInteger(anyPath.nonNegativeIntegerSpecification());
			return this.factory.anyPathSelector((k != null) ? k.getText() : null, posOrNull(k), p);
		}
		else if (ctx instanceof Cypher25Parser.AllPathContext allPath) {
			requireNoPathMode(allPath.pathMode());
			return this.factory.allPathSelector(p);
		}
		else if (ctx instanceof Cypher25Parser.ShortestGroupContext shortestGroup) {
			requireNoPathMode(shortestGroup.pathMode());
			var k = nonNegativeInteger(shortestGroup.nonNegativeIntegerSpecification());
			return this.factory.shortestGroupsSelector((k != null) ? k.getText() : null, posOrNull(k), p);
		}
		throw new UnsupportedOperationException();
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

	private PatternElement anonymousPattern(Cypher25Parser.AnonymousPatternContext ctx) {
		if (ctx.shortestPathPattern() != null) {
			return shortestPathPattern(ctx.shortestPathPattern());
		}
		return this.factory.pathPattern(patternElement(ctx.patternElement()));
	}

	private PatternElement shortestPathPattern(Cypher25Parser.ShortestPathPatternContext ctx) {
		var patternElement = patternElement(ctx.patternElement());
		if (ctx.SHORTEST_PATH() != null) {
			return this.factory.shortestPathPattern(pos(ctx), patternElement);
		}
		return this.factory.allShortestPathsPattern(pos(ctx), patternElement);
	}

	private PatternElement patternElement(Cypher25Parser.PatternElementContext ctx) {
		var atoms = new ArrayList<PatternAtom>();
		PathAtom pendingRelationship = null;
		for (var child : ctx.children) {
			if (child instanceof Cypher25Parser.QuantifierContext quantifier) {
				atoms.add(this.factory.quantifiedRelationship(pendingRelationship, quantifier(quantifier)));
				pendingRelationship = null;
				continue;
			}
			if (pendingRelationship != null) {
				atoms.add(pendingRelationship);
				pendingRelationship = null;
			}
			if (child instanceof Cypher25Parser.NodePatternContext nodePattern) {
				atoms.add(nodePattern(nodePattern));
			}
			else if (child instanceof Cypher25Parser.RelationshipPatternContext relationshipPattern) {
				pendingRelationship = relationshipPattern(relationshipPattern);
			}
			else if (child instanceof Cypher25Parser.ParenthesizedPathContext parenthesizedPath) {
				atoms.add(parenthesizedPath(parenthesizedPath));
			}
		}
		if (pendingRelationship != null) {
			atoms.add(pendingRelationship);
		}
		return this.factory.patternElement(atoms);
	}

	private PatternElement pathPatternNonEmpty(Cypher25Parser.PathPatternNonEmptyContext ctx) {
		var atoms = new ArrayList<PatternAtom>();
		for (var child : ctx.children) {
			if (child instanceof Cypher25Parser.NodePatternContext nodePattern) {
				atoms.add(nodePattern(nodePattern));
			}
			else if (child instanceof Cypher25Parser.RelationshipPatternContext relationshipPattern) {
				atoms.add(relationshipPattern(relationshipPattern));
			}
		}
		return this.factory.pathPattern(this.factory.patternElement(atoms));
	}

	NodeAtom nodePattern(Cypher25Parser.NodePatternContext ctx) {
		var v = (ctx.variable() != null) ? variable(ctx.variable()) : null;
		var labels = (ctx.labelExpression() != null) ? labelExpression(ctx.labelExpression(), EntityType.NODE) : null;
		var properties = (ctx.properties() != null) ? properties(ctx.properties()) : null;
		var predicate = (ctx.expression() != null) ? expression(ctx.expression()) : null;
		return this.factory.nodePattern(pos(ctx), v, labels, properties, predicate);
	}

	private PatternAtom parenthesizedPath(Cypher25Parser.ParenthesizedPathContext ctx) {
		var pattern = pattern(ctx.pattern());
		var where = (ctx.expression() != null) ? expression(ctx.expression()) : null;
		var quantifier = (ctx.quantifier() != null) ? quantifier(ctx.quantifier()) : null;
		return this.factory.parenthesizedPathPattern(pos(ctx), pattern, where, quantifier);
	}

	private PathAtom relationshipPattern(Cypher25Parser.RelationshipPatternContext ctx) {
		var v = (ctx.variable() != null) ? variable(ctx.variable()) : null;
		var types = (ctx.labelExpression() != null) ? labelExpression(ctx.labelExpression(), EntityType.RELATIONSHIP)
				: null;
		var pathLength = (ctx.pathLength() != null) ? pathLength(ctx.pathLength()) : null;
		var properties = (ctx.properties() != null) ? properties(ctx.properties()) : null;
		var predicate = (ctx.expression() != null) ? expression(ctx.expression()) : null;
		return this.factory.relationshipPattern(pos(ctx), ctx.leftArrow() != null, ctx.rightArrow() != null, v, types,
				pathLength, properties, predicate);
	}

	private PathLength pathLength(Cypher25Parser.PathLengthContext ctx) {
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

	private QuantifiedPathPattern.Quantifier quantifier(Cypher25Parser.QuantifierContext ctx) {
		if (ctx.PLUS() != null) {
			return this.factory.plusPathQuantifier(pos(ctx));
		}
		else if (ctx.TIMES() != null) {
			return this.factory.starPathQuantifier(pos(ctx));
		}
		else if (ctx.COMMA() == null) {
			var value = ctx.UNSIGNED_DECIMAL_INTEGER(0);
			return this.factory.fixedPathQuantifier(pos(ctx), pos(value.getSymbol()), value.getText());
		}
		return this.factory.intervalPathQuantifier(pos(ctx), posOrNull(ctx.from), posOrNull(ctx.to),
				(ctx.from != null) ? ctx.from.getText() : null, (ctx.to != null) ? ctx.to.getText() : null);
	}

	private Expression properties(Cypher25Parser.PropertiesContext ctx) {
		if (ctx.map() != null) {
			return map(ctx.map());
		}
		return parameter(ctx.parameter());
	}

	// Label expressions

	private Labels labelExpression(Cypher25Parser.LabelExpressionContext ctx, EntityType entityType) {
		return labelExpression4(ctx.labelExpression4(), entityType, ctx.IS() != null);
	}

	/**
	 * Translates a {@code labelExpression4}.
	 * @param ctx the label expression
	 * @param entityType the type of entity the labels refer to
	 * @param containsIs whether the expression was introduced with {@code IS}
	 * @return the label expression
	 */
	private Labels labelExpression4(Cypher25Parser.LabelExpression4Context ctx, EntityType entityType,
			boolean containsIs) {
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
			var rhs = labelExpression3((ParserRuleContext) child, entityType, containsIs);
			if (result == null) {
				result = rhs;
			}
			else if (colon) {
				result = this.factory.labelColonDisjunction(pos(operator), result, rhs, containsIs);
			}
			else {
				result = this.factory.labelDisjunction(pos(operator), result, rhs, containsIs);
			}
		}
		return result;
	}

	private Labels labelExpression3(ParserRuleContext ctx, EntityType entityType, boolean containsIs) {
		Labels result = null;
		Token operator = null;
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				operator = terminalNode.getSymbol();
				continue;
			}
			var rhs = labelExpression2((ParserRuleContext) child, entityType, containsIs);
			if (result == null) {
				result = rhs;
			}
			else if (operator.getType() == Cypher25Parser.AMPERSAND) {
				result = this.factory.labelConjunction(pos(operator), result, rhs, containsIs);
			}
			else {
				result = this.factory.labelColonConjunction(pos(operator), result, rhs, containsIs);
			}
		}
		return result;
	}

	private Labels labelExpression2(ParserRuleContext ctx, EntityType entityType, boolean containsIs) {
		var negations = new ArrayList<Token>();
		Labels result = null;
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				negations.add(terminalNode.getSymbol());
			}
			else {
				result = labelExpression1((ParserRuleContext) child, entityType, containsIs);
			}
		}
		for (int i = negations.size() - 1; i >= 0; --i) {
			result = this.factory.labelNegation(pos(negations.get(i)), result, containsIs);
		}
		return result;
	}

	private Labels labelExpression1(ParserRuleContext ctx, EntityType entityType, boolean containsIs) {
		if (ctx instanceof Cypher25Parser.ParenthesizedLabelExpressionContext parenthesized) {
			return labelExpression4(parenthesized.labelExpression4(), entityType, containsIs);
		}
		else if (ctx instanceof Cypher25Parser.AnyLabelContext) {
			return this.factory.labelWildcard(pos(ctx), containsIs);
		}
		else if (ctx instanceof Cypher25Parser.DynamicLabelContext dynamicLabel) {
			return dynamicLabel(dynamicLabel.dynamicAnyAllExpression(), entityType, containsIs);
		}
		else if (ctx instanceof Cypher25Parser.LabelNameContext labelName) {
			return this.factory.labelLeaf(pos(ctx), name(labelName.symbolicNameString()), entityType, containsIs);
		}
		throw new UnsupportedOperationException();
	}

	private Labels dynamicLabel(Cypher25Parser.DynamicAnyAllExpressionContext ctx, EntityType entityType,
			boolean containsIs) {
		var expression = expression(ctx.expression());
		return this.factory.dynamicLabelLeaf(pos(ctx), expression, entityType, ctx.ANY() == null, containsIs);
	}

	// Expressions

	Expression expression(Cypher25Parser.ExpressionContext ctx) {
		var expressions = ctx.expression11();
		var result = expression11(expressions.getFirst());
		for (int i = 1; i < expressions.size(); ++i) {
			result = this.factory.or(pos(ctx.OR(i - 1)), result, expression11(expressions.get(i)));
		}
		return result;
	}

	private Expression expression11(Cypher25Parser.Expression11Context ctx) {
		var expressions = ctx.expression10();
		var result = expression10(expressions.getFirst());
		for (int i = 1; i < expressions.size(); ++i) {
			result = this.factory.xor(pos(ctx.XOR(i - 1)), result, expression10(expressions.get(i)));
		}
		return result;
	}

	private Expression expression10(Cypher25Parser.Expression10Context ctx) {
		var expressions = ctx.expression9();
		var result = expression9(expressions.getFirst());
		for (int i = 1; i < expressions.size(); ++i) {
			result = this.factory.and(pos(ctx.AND(i - 1)), result, expression9(expressions.get(i)));
		}
		return result;
	}

	private Expression expression9(Cypher25Parser.Expression9Context ctx) {
		var result = expression8(ctx.expression8());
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
	private Expression expression8(Cypher25Parser.Expression8Context ctx) {
		Expression lhs = null;
		Token operator = null;
		var comparisons = new ArrayList<Expression>();
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				operator = terminalNode.getSymbol();
				continue;
			}
			var rhs = expression7((Cypher25Parser.Expression7Context) child);
			if (lhs != null) {
				comparisons.add(comparison(operator, lhs, rhs));
			}
			lhs = rhs;
		}
		if (comparisons.isEmpty()) {
			return lhs;
		}
		else if (comparisons.size() == 1) {
			return comparisons.getFirst();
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

	private Expression expression7(Cypher25Parser.Expression7Context ctx) {
		var lhs = expression6(ctx.expression6());
		var comparison = ctx.comparisonExpression6();
		if (comparison == null) {
			return lhs;
		}
		return comparisonExpression6(lhs, comparison);
	}

	private Expression comparisonExpression6(Expression lhs, Cypher25Parser.ComparisonExpression6Context comparison) {
		var p = pos(comparison);
		if (comparison instanceof Cypher25Parser.StringAndListComparisonContext stringAndList) {
			var rhs = expression6(stringAndList.expression6());
			if (stringAndList.REGEQ() != null) {
				return this.factory.regeq(p, lhs, rhs);
			}
			else if (stringAndList.STARTS() != null) {
				return this.factory.startsWith(p, lhs, rhs);
			}
			else if (stringAndList.ENDS() != null) {
				return this.factory.endsWith(p, lhs, rhs);
			}
			else if (stringAndList.CONTAINS() != null) {
				return this.factory.contains(p, lhs, rhs);
			}
			return this.factory.in(p, lhs, rhs);
		}
		else if (comparison instanceof Cypher25Parser.NullComparisonContext nullComparison) {
			return (nullComparison.NOT() != null) ? this.factory.isNotNull(p, lhs) : this.factory.isNull(p, lhs);
		}
		else if (comparison instanceof Cypher25Parser.TypeComparisonContext typeComparison) {
			var type = typeComparison.type().getText();
			return (typeComparison.NOT() != null) ? this.factory.isNotTyped(p, lhs, type)
					: this.factory.isTyped(p, lhs, type);
		}
		else if (comparison instanceof Cypher25Parser.NormalFormComparisonContext normalFormComparison) {
			var normalForm = normalForm(normalFormComparison.normalForm());
			return (normalFormComparison.NOT() != null) ? this.factory.isNotNormalized(p, lhs, normalForm)
					: this.factory.isNormalized(p, lhs, normalForm);
		}
		else if (comparison instanceof Cypher25Parser.LabelComparisonContext labelComparison) {
			var labels = labelExpression4(labelComparison.labelExpression4(), EntityType.UNKNOWN,
					labelComparison.IS() != null);
			var predicate = this.factory.labelExpressionPredicate(lhs, labels);
			return (labelComparison.NOT() != null) ? this.factory.not(p, predicate) : predicate;
		}
		throw new UnsupportedOperationException();
	}

	private static String normalForm(Cypher25Parser.NormalFormContext ctx) {
		return (ctx != null) ? ctx.getText().toUpperCase(Locale.ROOT) : "NFC";
	}

	private Expression expression6(Cypher25Parser.Expression6Context ctx) {
		Expression result = null;
		Token operator = null;
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				operator = terminalNode.getSymbol();
				continue;
			}
			var rhs = expression5((Cypher25Parser.Expression5Context) child);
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

	private Expression expression5(Cypher25Parser.Expression5Context ctx) {
		Expression result = null;
		Token operator = null;
		for (var child : ctx.children) {
			if (child instanceof TerminalNode terminalNode) {
				operator = terminalNode.getSymbol();
				continue;
			}
			var rhs = expression4((Cypher25Parser.Expression4Context) child);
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

	private Expression expression4(Cypher25Parser.Expression4Context ctx) {
		var expressions = ctx.expression3();
		var result = expression3(expressions.getFirst());
		for (int i = 1; i < expressions.size(); ++i) {
			result = this.factory.pow(pos(ctx.POW(i - 1)), result, expression3(expressions.get(i)));
		}
		return result;
	}

	private Expression expression3(Cypher25Parser.Expression3Context ctx) {
		var e = expression2(ctx.expression2());
		if (ctx.PLUS() != null) {
			return this.factory.unaryPlus(pos(ctx), e);
		}
		else if (ctx.MINUS() != null) {
			return this.factory.unaryMinus(pos(ctx), e);
		}
		return e;
	}

	private Expression expression2(Cypher25Parser.Expression2Context ctx) {
		var result = expression1(ctx.expression1());
		for (var postFix : ctx.postFix()) {
			if (postFix instanceof Cypher25Parser.PropertyPostfixContext propertyPostfix) {
				result = property(result, propertyPostfix.property());
			}
			else if (postFix instanceof Cypher25Parser.IndexPostfixContext indexPostfix) {
				result = this.factory.listLookup(result, expression(indexPostfix.expression()));
			}
			else if (postFix instanceof Cypher25Parser.RangePostfixContext rangePostfix) {
				var start = (rangePostfix.fromExp != null) ? expression(rangePostfix.fromExp) : null;
				var end = (rangePostfix.toExp != null) ? expression(rangePostfix.toExp) : null;
				result = this.factory.listSlice(pos(rangePostfix), result, start, end);
			}
		}
		return result;
	}

	private Property property(Expression subject, Cypher25Parser.PropertyContext ctx) {
		return this.factory.property(subject, stringPos(ctx.propertyKeyName().symbolicNameString()));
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
		var last = postFixes.getLast();
		if (last instanceof Cypher25Parser.IndexPostfixContext) {
			return true;
		}
		else if (last instanceof Cypher25Parser.PropertyPostfixContext) {
			return false;
		}
		throw new UnsupportedOperationException();
	}

	@SuppressWarnings("squid:S3776") // It's a big dispatch, but a flat one
	private Expression expression1(Cypher25Parser.Expression1Context ctx) {
		var child = ctx.getChild(0);
		if (child instanceof Cypher25Parser.LiteralContext literal) {
			return literal(literal);
		}
		else if (child instanceof Cypher25Parser.ParameterContext parameter) {
			return parameter(parameter);
		}
		else if (child instanceof Cypher25Parser.CaseExpressionContext caseExpression) {
			return caseExpression(caseExpression);
		}
		else if (child instanceof Cypher25Parser.ExtendedCaseExpressionContext extendedCaseExpression) {
			return extendedCaseExpression(extendedCaseExpression);
		}
		else if (child instanceof Cypher25Parser.CountStarContext countStar) {
			return this.factory.newCountStar(pos(countStar));
		}
		else if (child instanceof Cypher25Parser.ExistsExpressionContext exists) {
			if (exists.queryWithLocalDefinitions() != null) {
				return this.factory.existsExpression(pos(exists), null, null,
						queryWithLocalDefinitions(exists.queryWithLocalDefinitions()), null);
			}
			var matchMode = matchMode(exists.matchMode());
			return this.factory.existsExpression(pos(exists), matchMode, patternList(exists.patternList()), null,
					whereClause(exists.whereClause()));
		}
		else if (child instanceof Cypher25Parser.CountExpressionContext count) {
			if (count.queryWithLocalDefinitions() != null) {
				return this.factory.countExpression(pos(count), null, null,
						queryWithLocalDefinitions(count.queryWithLocalDefinitions()), null);
			}
			var matchMode = matchMode(count.matchMode());
			return this.factory.countExpression(pos(count), matchMode, patternList(count.patternList()), null,
					whereClause(count.whereClause()));
		}
		else if (child instanceof Cypher25Parser.CollectExpressionContext collect) {
			return this.factory.collectExpression(pos(collect),
					queryWithLocalDefinitions(collect.queryWithLocalDefinitions()));
		}
		else if (child instanceof Cypher25Parser.MapProjectionContext mapProjection) {
			return mapProjection(mapProjection);
		}
		else if (child instanceof Cypher25Parser.ListComprehensionContext listComprehension) {
			return listComprehension(listComprehension);
		}
		else if (child instanceof Cypher25Parser.ListLiteralContext listLiteral) {
			var values = new ArrayList<Expression>();
			for (var expression : listLiteral.expression()) {
				values.add(expression(expression));
			}
			return this.factory.listLiteral(pos(listLiteral), values);
		}
		else if (child instanceof Cypher25Parser.PatternComprehensionContext patternComprehension) {
			return patternComprehension(patternComprehension);
		}
		else if (child instanceof Cypher25Parser.ReduceExpressionContext reduce) {
			var accumulator = variable(reduce.variable(0));
			var initialValue = expression(reduce.expression(0));
			var v = variable(reduce.variable(1));
			var list = expression(reduce.expression(1));
			var innerExpression = expression(reduce.expression(2));
			return this.factory.reduceExpression(pos(reduce), accumulator, initialValue, v, list, innerExpression);
		}
		else if (child instanceof Cypher25Parser.ListItemsPredicateContext listItemsPredicate) {
			return listItemsPredicate(listItemsPredicate);
		}
		else if (child instanceof Cypher25Parser.NormalizeFunctionContext normalizeFunction) {
			var e = expression(normalizeFunction.expression());
			return this.factory.normalizeExpression(pos(normalizeFunction), e,
					normalForm(normalizeFunction.normalForm()));
		}
		else if (child instanceof Cypher25Parser.TrimFunctionContext trimFunction) {
			return trimFunction(trimFunction);
		}
		else if (child instanceof Cypher25Parser.PatternExpressionContext patternExpression) {
			return this.factory.patternExpression(pos(patternExpression),
					pathPatternNonEmpty(patternExpression.pathPatternNonEmpty()));
		}
		else if (child instanceof Cypher25Parser.ShortestPathExpressionContext shortestPathExpression) {
			return this.factory.patternExpression(pos(shortestPathExpression),
					shortestPathPattern(shortestPathExpression.shortestPathPattern()));
		}
		else if (child instanceof Cypher25Parser.ParenthesizedExpressionContext parenthesizedExpression) {
			return expression(parenthesizedExpression.expression());
		}
		else if (child instanceof Cypher25Parser.FunctionInvocationContext functionInvocation) {
			return functionInvocation(functionInvocation);
		}
		else if (child instanceof Cypher25Parser.VariableContext variable) {
			return variable(variable);
		}
		throw new UnsupportedOperationException();
	}

	private Expression literal(Cypher25Parser.LiteralContext ctx) {
		var p = pos(ctx);
		if (ctx instanceof Cypher25Parser.NumericLiteralContext numericLiteral) {
			return numberLiteral(numericLiteral.numberLiteral());
		}
		else if (ctx instanceof Cypher25Parser.StringsLiteralContext stringsLiteral) {
			return this.factory.newString(p, pos(stringsLiteral.getStop()),
					stringLiteralValue(stringsLiteral.stringLiteral()));
		}
		else if (ctx instanceof Cypher25Parser.OtherLiteralContext otherLiteral) {
			return map(otherLiteral.map());
		}
		else if (ctx instanceof Cypher25Parser.BooleanLiteralContext booleanLiteral) {
			return (booleanLiteral.TRUE() != null) ? this.factory.newTrueLiteral(p) : this.factory.newFalseLiteral(p);
		}
		else if (ctx instanceof Cypher25Parser.KeywordLiteralContext keywordLiteral) {
			if (keywordLiteral.NAN() != null) {
				return this.factory.newNaNLiteral(p);
			}
			else if (keywordLiteral.NULL() != null) {
				return this.factory.newNullLiteral(p);
			}
			return this.factory.newInfinityLiteral(p);
		}
		throw new UnsupportedOperationException();
	}

	private Expression numberLiteral(Cypher25Parser.NumberLiteralContext ctx) {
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

	private Expression map(Cypher25Parser.MapContext ctx) {
		var keys = new ArrayList<StringPos>();
		var values = new ArrayList<Expression>();
		var expressions = ctx.expression();
		var propertyKeyNames = ctx.propertyKeyName();
		for (int i = 0; i < propertyKeyNames.size(); ++i) {
			keys.add(stringPos(propertyKeyNames.get(i).symbolicNameString()));
			values.add(expression(expressions.get(i)));
		}
		return this.factory.mapLiteral(pos(ctx), keys, values);
	}

	private Parameter<?> parameter(Cypher25Parser.ParameterContext ctx) {
		var parameterName = ctx.parameterName();
		if (parameterName.symbolicNameString() != null) {
			var v = this.factory.newVariable(pos(parameterName), name(parameterName.symbolicNameString()));
			return this.factory.newParameter(pos(ctx), v);
		}
		return this.factory.newParameter(pos(ctx), parameterName.getText());
	}

	private Expression caseExpression(Cypher25Parser.CaseExpressionContext ctx) {
		var whens = new ArrayList<Expression>();
		var thens = new ArrayList<Expression>();
		for (var alternative : ctx.caseAlternative()) {
			whens.add(expression(alternative.expression(0)));
			thens.add(expression(alternative.expression(1)));
		}
		var elseExpression = (ctx.expression() != null) ? expression(ctx.expression()) : null;
		return this.factory.caseExpression(pos(ctx), null, whens, thens, elseExpression);
	}

	private Expression extendedCaseExpression(Cypher25Parser.ExtendedCaseExpressionContext ctx) {
		var caseExpression = expression(ctx.expression(0));
		var whens = new ArrayList<Expression>();
		var thens = new ArrayList<Expression>();
		for (var alternative : ctx.extendedCaseAlternative()) {
			var operands = alternative.extendedWhen();
			for (var operand : operands) {
				whens.add(whenOperand(caseExpression, operand));
			}
			var then = expression(alternative.expression());
			for (int i = 0; i < operands.size(); ++i) {
				thens.add(then);
			}
		}
		var elseExpression = (ctx.elseExp != null) ? expression(ctx.elseExp) : null;
		return this.factory.caseExpression(pos(ctx), caseExpression, whens, thens, elseExpression);
	}

	private Expression whenOperand(Expression lhs, Cypher25Parser.ExtendedWhenContext ctx) {
		var p = pos(ctx);
		if (ctx instanceof Cypher25Parser.WhenAdvancedComparisonContext advancedComparison) {
			return comparisonExpression6(lhs, advancedComparison.comparisonExpression6());
		}
		else if (ctx instanceof Cypher25Parser.WhenSimpleComparisonContext simpleComparison) {
			var operator = ((TerminalNode) simpleComparison.getChild(0)).getSymbol();
			return comparison(operator, lhs, expression7(simpleComparison.expression7()));
		}
		else if (ctx instanceof Cypher25Parser.WhenEqualsContext whenEquals) {
			return this.factory.eq(p, lhs, expression(whenEquals.expression()));
		}
		throw new UnsupportedOperationException();
	}

	private Expression mapProjection(Cypher25Parser.MapProjectionContext ctx) {
		var v = variable(ctx.variable());
		var items = new ArrayList<Expression>();
		for (var element : ctx.mapProjectionElement()) {
			if (element.COLON() != null) {
				var key = stringPos(element.propertyKeyName().symbolicNameString());
				items.add(this.factory.mapProjectionLiteralEntry(key, expression(element.expression())));
			}
			else if (element.property() != null) {
				items.add(this.factory
					.mapProjectionProperty(stringPos(element.property().propertyKeyName().symbolicNameString())));
			}
			else if (element.variable() != null) {
				items.add(this.factory.mapProjectionVariable(variable(element.variable())));
			}
			else {
				items.add(this.factory.mapProjectionAll(pos(element)));
			}
		}
		return this.factory.mapProjection(pos(ctx), v, items);
	}

	private Expression listComprehension(Cypher25Parser.ListComprehensionContext ctx) {
		var v = variable(ctx.variable());
		var list = expression(ctx.expression(0));
		var where = (ctx.whereExp != null) ? expression(ctx.whereExp) : null;
		var projection = (ctx.barExp != null) ? expression(ctx.barExp) : null;
		return this.factory.listComprehension(pos(ctx), v, list, where, projection);
	}

	private Expression patternComprehension(Cypher25Parser.PatternComprehensionContext ctx) {
		var v = (ctx.variable() != null) ? variable(ctx.variable()) : null;
		var pattern = pathPatternNonEmpty(ctx.pathPatternNonEmpty());
		var where = (ctx.whereExp != null) ? expression(ctx.whereExp) : null;
		var projection = expression(ctx.barExp);
		return this.factory.patternComprehension(pos(ctx), pos(ctx.pathPatternNonEmpty()), v, pattern, where,
				projection);
	}

	private Expression listItemsPredicate(Cypher25Parser.ListItemsPredicateContext ctx) {
		var p = pos(ctx);
		var v = variable(ctx.variable());
		var list = expression(ctx.inExp);
		var where = (ctx.whereExp != null) ? expression(ctx.whereExp) : null;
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

	private Expression trimFunction(Cypher25Parser.TrimFunctionContext ctx) {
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
		var trimCharacterString = (ctx.trimCharacterString != null) ? expression(ctx.trimCharacterString) : null;
		var trimSource = expression(ctx.trimSource);
		return this.factory.trimFunction(pos(ctx), trimSpecification, trimCharacterString, trimSource);
	}

	private Expression functionInvocation(Cypher25Parser.FunctionInvocationContext ctx) {
		var functionName = ctx.functionName();
		var namespace = namespace(functionName.namespace());
		var name = name(functionName.symbolicNameString());
		var arguments = new ArrayList<Expression>();
		for (var argument : ctx.functionArgument()) {
			arguments.add(expression(argument.expression()));
		}
		return this.factory.functionInvocation(pos(ctx), pos(functionName.symbolicNameString()), namespace, name,
				ctx.DISTINCT() != null, arguments, false);
	}

	private static List<String> namespace(Cypher25Parser.NamespaceContext ctx) {
		var result = new ArrayList<String>();
		for (var part : ctx.symbolicNameString()) {
			result.add(name(part));
		}
		return result;
	}

	private Expression variable(Cypher25Parser.VariableContext ctx) {
		return this.factory.newVariable(pos(ctx), name(ctx));
	}

	// Names and literals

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

	private static String stringLiteralValue(Cypher25Parser.StringLiteralContext ctx) {
		var text = ctx.getText();
		return unescapeString(text.substring(1, text.length() - 1));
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
	 * Collects static and dynamic labels for {@code SET} and {@code REMOVE}.
	 */
	private static final class NodeLabels {

		private final List<StringPos> staticLabels = new ArrayList<>();

		private final List<Expression> dynamicLabels = new ArrayList<>();

	}

}
