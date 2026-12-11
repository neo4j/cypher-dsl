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
import java.util.Collection;
import java.util.Collections;
import java.util.EnumSet;
import java.util.Iterator;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.function.Function;
import java.util.function.UnaryOperator;
import java.util.stream.Stream;

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.AliasedExpression;
import org.neo4j.cypherdsl.core.Case;
import org.neo4j.cypherdsl.core.Clause;
import org.neo4j.cypherdsl.core.Clauses;
import org.neo4j.cypherdsl.core.Cypher;
import org.neo4j.cypherdsl.core.ExposesRelationships;
import org.neo4j.cypherdsl.core.Expression;
import org.neo4j.cypherdsl.core.Finish;
import org.neo4j.cypherdsl.core.FunctionInvocation;
import org.neo4j.cypherdsl.core.Hint;
import org.neo4j.cypherdsl.core.IdentifiableElement;
import org.neo4j.cypherdsl.core.KeyValueMapEntry;
import org.neo4j.cypherdsl.core.Labels;
import org.neo4j.cypherdsl.core.MapExpression;
import org.neo4j.cypherdsl.core.MapProjection;
import org.neo4j.cypherdsl.core.MergeAction;
import org.neo4j.cypherdsl.core.NamedPath;
import org.neo4j.cypherdsl.core.Node;
import org.neo4j.cypherdsl.core.NodeLabel;
import org.neo4j.cypherdsl.core.Operation;
import org.neo4j.cypherdsl.core.Operator;
import org.neo4j.cypherdsl.core.Parameter;
import org.neo4j.cypherdsl.core.PatternComprehension;
import org.neo4j.cypherdsl.core.PatternElement;
import org.neo4j.cypherdsl.core.PatternSelector;
import org.neo4j.cypherdsl.core.Property;
import org.neo4j.cypherdsl.core.PropertyLookup;
import org.neo4j.cypherdsl.core.QuantifiedPathPattern;
import org.neo4j.cypherdsl.core.Relationship;
import org.neo4j.cypherdsl.core.RelationshipPattern;
import org.neo4j.cypherdsl.core.Return;
import org.neo4j.cypherdsl.core.Set;
import org.neo4j.cypherdsl.core.SortItem;
import org.neo4j.cypherdsl.core.Statement;
import org.neo4j.cypherdsl.core.StringLiteral;
import org.neo4j.cypherdsl.core.SymbolicName;
import org.neo4j.cypherdsl.core.Where;
import org.neo4j.cypherdsl.core.ast.TypedSubtree;
import org.neo4j.cypherdsl.core.ast.Visitable;
import org.neo4j.cypherdsl.parser.ClauseOrReturnFactory.ReturnContext;

import static org.apiguardian.api.API.Status.INTERNAL;

/**
 * A factory creating Cypher-DSL AST elements that can be used for creating conditions,
 * patterns to match etc. It is driven by {@link CypherDslParseTreeWalker} that walks the
 * parse tree produced by Neo4j's ANTLR based Cypher 25 parser. Originally, this class
 * implemented Neo4j's {@code ASTFactory} for the JavaCC based parser and therefore still
 * follows its shape.
 *
 * @author Michael J. Simons
 * @since 2021.3.0
 */
@API(status = INTERNAL, since = "2021.3.0")
final class CypherDslASTFactory {

	private static CypherDslASTFactory instanceFromDefaultOptions;

	private final Options options;

	private CypherDslASTFactory(Options options) {
		this.options = options;
	}

	static CypherDslASTFactory getInstance(Options options) {

		CypherDslASTFactory instance;

		if (options != null && !options.areDefault()) {
			instance = new CypherDslASTFactory(options);
		}
		else {
			instance = instanceFromDefaultOptions;
			if (instance == null) {
				synchronized (CypherDslASTFactory.class) {
					instance = instanceFromDefaultOptions;
					if (instance == null) {
						instanceFromDefaultOptions = new CypherDslASTFactory(
								Optional.ofNullable(options).orElseGet(Options::defaultOptions));
						instance = instanceFromDefaultOptions;
					}
				}
			}
		}

		return instance;
	}

	static void isInstanceOf(Class<?> type, Object obj, String message) {
		if (type == null) {
			throw new IllegalArgumentException("Type to check against must not be null");
		}
		if (!type.isInstance(obj)) {
			throw new IllegalArgumentException(message);
		}
	}

	private static void notNull(Object object, String message) {
		if (object == null) {
			throw new IllegalArgumentException(message);
		}
	}

	private static SymbolicName assertSymbolicName(Expression v) {

		if (v == null) {
			return null;
		}

		isInstanceOf(SymbolicName.class, v,
				"An invalid type has been generated where a SymbolicName was required. Generated type was "
						+ v.getClass().getName());
		return (SymbolicName) v;
	}

	private String[] computeFinalLabelList(LabelParsedEventType event, List<StringPos> inputLabels) {

		return (inputLabels != null) ? this.options.getLabelFilter()
			.apply(event, inputLabels.stream().map(v -> v.string()).toList())
			.toArray(new String[0]) : new String[0];
	}

	private String[] computeFinalTypeList(TypeParsedEventType event, Labels inputTypes) {

		if (inputTypes == null) {
			return new String[0];
		}

		if ((inputTypes.isNegated() && inputTypes.getValue().size() > 1)
				|| inputTypes.getType() == Labels.Type.CONJUNCTION) {
			throw new UnsupportedOperationException(
					"Expressions for relationship types are not supported in Cypher-DSL");
		}

		Collection<String> types = inputTypes.getStaticValues();
		// The input named types but none could be collected: they are all dynamic.
		// Returning an empty array here renders as "any type" — strictly broader
		// than what was submitted.
		if (types.isEmpty() && !inputTypes.isEmpty()) {
			throw new UnsupportedOperationException(
					"Expressions for relationship types are not supported in Cypher-DSL");
		}

		return this.options.getTypeFilter().apply(event, types).toArray(new String[0]);
	}

	private <T extends Expression> T applyCallbacksFor(ExpressionCreatedEventType type, T newExpression) {
		return applyCallbacksFor(type, List.of(newExpression)).get(0);
	}

	@SuppressWarnings("unchecked")
	private <T extends Expression> List<T> applyCallbacksFor(ExpressionCreatedEventType type, List<T> expressions) {

		var callbacks = this.options.getOnNewExpressionCallbacks().getOrDefault(type, List.of());
		if (callbacks.isEmpty()) {
			return expressions;
		}

		var chainedCallbacks = callbacks.stream().reduce(Function.identity(), Function::andThen);
		return expressions.stream().map(e -> (T) chainedCallbacks.apply(e)).toList();
	}

	@SuppressWarnings("unchecked")
	private <T extends Visitable> T applyCallbacksFor(InvocationCreatedEventType type, T newExpression) {

		var callbacks = this.options.getOnNewInvocationCallbacks().getOrDefault(type, List.of());
		if (callbacks.isEmpty()) {
			return newExpression;
		}

		Visitable result = newExpression;
		for (UnaryOperator<Visitable> callback : callbacks) {
			result = callback.apply(result);
		}
		return (T) result;
	}

	Statement newSingleQuery(InputPosition p, List<ClauseOrReturnFactory> clauses) {
		return newSingleQuery(clauses);
	}

	Statement newSingleQuery(List<ClauseOrReturnFactory> clauses) {
		return Statement.of(clauses.stream().map(ClauseOrReturnFactory::toClause).toList());
	}

	Statement newUnion(InputPosition p, Statement lhs, Statement rhs, boolean all) {
		if (all) {
			return Cypher.unionAll(lhs, rhs);
		}
		else {
			return Cypher.union(lhs, rhs);
		}
	}

	ClauseOrReturnFactory filterClause(InputPosition p, Expression condition) {
		return new ClauseOrReturnFactory(Clauses.filter(condition));
	}

	AliasedExpression letItem(InputPosition p, Expression variable, Expression expression) {
		return expression.as(assertSymbolicName(variable));
	}

	ClauseOrReturnFactory letClause(InputPosition p, List<AliasedExpression> items) {
		return new ClauseOrReturnFactory(Clauses.let(items));
	}

	Statement newSequentialQuery(List<Statement> statements) {
		return Cypher.next(statements);
	}

	ClauseOrReturnFactory newFinishClause(InputPosition p) {
		return new ClauseOrReturnFactory(Finish.create());
	}

	List<ClauseOrReturnFactory.ReturnExpressionFactory> newReturnItems(InputPosition p, boolean returnAll,
			List<ClauseOrReturnFactory.ReturnExpressionFactory> returnItems) {
		var finalReturnItems = returnItems;

		if (returnAll) {
			finalReturnItems = Stream.concat(Stream.of(ctx -> Cypher.asterisk()), finalReturnItems.stream()).toList();
		}

		if (finalReturnItems.isEmpty()) {
			if (!returnAll) {
				throw new IllegalArgumentException("Cannot return nothing.");
			}
			finalReturnItems = Collections.singletonList(ctx -> Cypher.asterisk());
		}
		return finalReturnItems;
	}

	ClauseOrReturnFactory newReturnClause(InputPosition p, boolean distinct,
			List<ClauseOrReturnFactory.ReturnExpressionFactory> returnItems, List<SortItem> sortItems,
			InputPosition orderPos, Expression skip, InputPosition skipPosition, Expression limit,
			InputPosition limitPosition) {

		ClauseOrReturnFactory.ReturnFactory f = context -> {
			var finalReturnItems = returnItems.stream().map(f1 -> f1.create(context)).toList();
			return this.options.getReturnClauseFactory()
				.apply(new ReturnDefinition(distinct, finalReturnItems, sortItems, skip, limit));
		};

		return new ClauseOrReturnFactory(f);
	}

	ClauseOrReturnFactory.ReturnExpressionFactory newReturnItem(InputPosition p, Expression e, Expression v) {

		var s = assertSymbolicName(v);
		return context -> applyCallbacksFor(context.eventType(), e.as(s));
	}

	ClauseOrReturnFactory.ReturnExpressionFactory newReturnItem(InputPosition p, Expression e, int eStartOffset,
			int eEndOffset) {
		return context -> applyCallbacksFor(context.eventType(), e);
	}

	SortItem orderDesc(InputPosition p, Expression e) {
		return e.descending();
	}

	SortItem orderAsc(InputPosition p, Expression e) {
		return e.ascending();
	}

	ClauseOrReturnFactory withClause(InputPosition p, ClauseOrReturnFactory returnClause, Where where) {

		Return finalReturn;
		if (returnClause.returnFactory() != null) {
			finalReturn = returnClause.returnFactory()
				.create(new ReturnContext(ExpressionCreatedEventType.ON_WITH_ITEM));
		}
		else if (returnClause.clause() instanceof Return aReturn) {
			finalReturn = aReturn;
		}
		else {
			throw new IllegalArgumentException("Unexpected type of clause in WITH");
		}

		return new ClauseOrReturnFactory(Clauses.with(finalReturn, where));
	}

	ClauseOrReturnFactory matchClause(InputPosition p, boolean optional, List<PatternElement> patternElements,
			InputPosition patternPos, List<Hint> hints, Where whereIn) {

		var patternElementCallbacks = this.options.getOnNewPatternElementCallbacks()
			.getOrDefault(PatternElementCreatedEventType.ON_MATCH, List.of());
		List<PatternElement> openForTransformation = new ArrayList<>();
		for (PatternElement patternElement : patternElements) {
			if (patternElement instanceof NodeAtom nodeAtom) {
				openForTransformation.add(nodeAtom.value());
			}
			else {
				openForTransformation.add(patternElement);
			}
		}
		var transformedPatternElements = transformIfPossible(patternElementCallbacks, openForTransformation);

		return new ClauseOrReturnFactory(this.options.getMatchClauseFactory()
			.apply(new MatchDefinition(optional, transformedPatternElements, whereIn, hints)));
	}

	private List<PatternElement> transformIfPossible(List<UnaryOperator<PatternElement>> callbacks,
			List<PatternElement> patternElements) {
		if (callbacks.isEmpty()) {
			return patternElements;
		}

		@SuppressWarnings("squid:S4276") // The function is needed due to the assigment
		// below
		var transformer = Function.<PatternElement>identity();
		for (UnaryOperator<PatternElement> callback : callbacks) {
			transformer = transformer.andThen(callback);
		}
		return patternElements.stream().map(transformer).filter(Objects::nonNull).toList();
	}

	Hint usingIndexHint(InputPosition p, Expression v, String labelOrRelType, List<String> properties, boolean seekOnly,
			HintIndexType indexType) {

		// We build nodes here. As of now, the node isn't used anyway, but only the label
		// will be used down further the AST.
		// It is easier than introduce a new common abstraction of label and relationship
		// type (probably
		// in line with the decision made for the parser)
		var node = Cypher.node(labelOrRelType).named(assertSymbolicName(v));
		return Hint.useIndexFor(seekOnly, properties.stream().map(node::property).toArray(Property[]::new));
	}

	Hint usingJoin(InputPosition p, List<Expression> joinVariables) {

		return Hint.useJoinOn(
				joinVariables.stream().map(CypherDslASTFactory::assertSymbolicName).toArray(SymbolicName[]::new));
	}

	Hint usingScan(InputPosition p, Expression v, String label) {

		var s = assertSymbolicName(v);
		// Same note applies as with usingIndexHint in regard to relationships
		return Hint.useScanFor(Cypher.node(label).named(s));
	}

	ClauseOrReturnFactory createClause(InputPosition p, List<PatternElement> patternElements) {

		var callbacks = this.options.getOnNewPatternElementCallbacks()
			.getOrDefault(PatternElementCreatedEventType.ON_CREATE, List.of());
		return new ClauseOrReturnFactory(Clauses.create(transformIfPossible(callbacks,
				patternElements.stream().map(v -> (v instanceof NodeAtom n) ? n.value() : v).toList())));
	}

	ClauseOrReturnFactory setClause(InputPosition p, List<Expression> setItems) {
		return new ClauseOrReturnFactory(Clauses.set(setItems));
	}

	Operation setProperty(Property property, Expression value) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_SET_PROPERTY, property.to(value));
	}

	Expression setDynamicProperty(Expression dynamicProperty, Expression value) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_SET_PROPERTY, Cypher.set(dynamicProperty, value));
	}

	Operation setVariable(Expression v, Expression value) {

		return applyCallbacksFor(ExpressionCreatedEventType.ON_SET_VARIABLE, Cypher.set(v, value));
	}

	Operation addAndSetVariable(Expression v, Expression value) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_ADD_AND_SET_VARIABLE, Cypher.mutate(v, value));
	}

	Expression setLabels(Expression v, List<StringPos> values, List<Expression> dynamicLabels, boolean containsIs) {

		var s = assertSymbolicName(v);
		Operation operation;
		if (values.isEmpty() && !(dynamicLabels == null || dynamicLabels.isEmpty())) {
			var labels = Cypher.allLabels(dynamicLabels.get(0));
			for (var e : dynamicLabels.subList(1, dynamicLabels.size())) {
				labels = labels.conjunctionWith(Cypher.allLabels(e));
			}
			operation = Cypher.setLabel(Cypher.anyNode(s), labels);
		}
		else {
			var labels = computeFinalLabelList(LabelParsedEventType.ON_SET, values);
			operation = Cypher.setLabel(Cypher.anyNode(s), labels);
		}
		return applyCallbacksFor(ExpressionCreatedEventType.ON_SET_LABELS, operation);
	}

	ClauseOrReturnFactory removeClause(InputPosition p, List<Expression> removeItems) {
		return new ClauseOrReturnFactory(Clauses.remove(removeItems));
	}

	Expression removeProperty(Property property) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_REMOVE_PROPERTY, property);
	}

	Expression removeDynamicProperty(Expression dynamicProperty) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_REMOVE_PROPERTY, dynamicProperty);
	}

	Expression removeLabels(Expression v, List<StringPos> values, List<Expression> dynamicLabels, boolean containsIs) {

		var s = assertSymbolicName(v);
		var labels = computeFinalLabelList(LabelParsedEventType.ON_REMOVE, values);
		return applyCallbacksFor(ExpressionCreatedEventType.ON_REMOVE_LABELS,
				Cypher.removeLabel(Cypher.anyNode(s), labels));
	}

	ClauseOrReturnFactory deleteClause(InputPosition p, boolean detach, List<Expression> expressions) {
		return new ClauseOrReturnFactory(
				Clauses.delete(detach, applyCallbacksFor(ExpressionCreatedEventType.ON_DELETE_ITEM, expressions)));
	}

	ClauseOrReturnFactory unwindClause(InputPosition p, Expression e, Expression v) {
		return new ClauseOrReturnFactory(Clauses.unwind(e, assertSymbolicName(v)));
	}

	ClauseOrReturnFactory mergeClause(InputPosition p, PatternElement patternElementIn,
			List<ClauseOrReturnFactory> setClauses, List<MergeActionType> actionTypes, List<InputPosition> positions) {

		var patternElement = (patternElementIn instanceof NodeAtom n) ? n.value() : patternElementIn;
		var mergeActions = new ArrayList<MergeAction>();
		if (setClauses != null && !setClauses.isEmpty() && actionTypes != null && !actionTypes.isEmpty()) {

			var iteratorClauses = setClauses.iterator();
			var iteratorTypes = actionTypes.iterator();
			while (iteratorClauses.hasNext() && iteratorTypes.hasNext()) {
				var type = iteratorTypes.next();
				switch (type) {
					case OnCreate -> mergeActions
						.add(MergeAction.of(MergeAction.Type.ON_CREATE, (Set) iteratorClauses.next().toClause()));
					case OnMatch -> mergeActions
						.add(MergeAction.of(MergeAction.Type.ON_MATCH, (Set) iteratorClauses.next().toClause()));
				}
			}
		}

		var callbacks = this.options.getOnNewPatternElementCallbacks()
			.getOrDefault(PatternElementCreatedEventType.ON_MERGE, List.of());
		return new ClauseOrReturnFactory(
				Clauses.merge(transformIfPossible(callbacks, List.of(patternElement)), mergeActions));
	}

	ClauseOrReturnFactory callClause(InputPosition p, InputPosition namespacePosition,
			InputPosition procedureNamePosition, InputPosition procedureResultPosition, List<String> namespace,
			String name, List<Expression> arguments, boolean yieldAll, List<Expression> resultItems, Where where,
			boolean optional) {
		var intermediateResult = Clauses.callClause(namespace, name, arguments,
				(!yieldAll || (resultItems != null)) ? resultItems : List.of(Cypher.asterisk()), where);
		if (optional) {
			throw new IllegalArgumentException("Cannot render optional call clause");
		}
		return new ClauseOrReturnFactory(applyCallbacksFor(InvocationCreatedEventType.ON_CALL, intermediateResult));
	}

	Expression callResultItem(InputPosition p, String name, Expression alias) {
		var finalName = Cypher.name(name);
		if (alias != null) {
			return finalName.as(assertSymbolicName(alias));
		}
		return finalName;
	}

	PatternElement patternWithSelector(PatternSelector patternSelector, PatternElement patternPart) {
		return NamedPath.select(patternSelector, patternPart);
	}

	PatternElement namedPattern(Expression v, PatternElement patternElement) {
		return Cypher.path(assertSymbolicName(v)).definedBy(patternElement);
	}

	PatternElement shortestPathPattern(InputPosition p, PatternElement patternElement) {

		isInstanceOf(RelationshipPattern.class, patternElement,
				"Only relationship patterns are supported for the shortestPath function.");

		return new ExpressionAsPatternElementWrapper(
				FunctionInvocation.create(PatternElementFunctions.SHORTEST_PATH, patternElement));
	}

	PatternElement allShortestPathsPattern(InputPosition p, PatternElement patternElement) {

		isInstanceOf(RelationshipPattern.class, patternElement,
				"Only relationship patterns are supported for the allShortestPaths function.");

		return new ExpressionAsPatternElementWrapper(
				FunctionInvocation.create(PatternElementFunctions.ALL_SHORTEST_PATHS, patternElement));
	}

	PatternElement pathPattern(PatternElement patternElement) {
		return patternElement;
	}

	@SuppressWarnings("squid:S3776") // Yep, it's complex
	PatternElement patternElement(List<PatternAtom> atoms) {

		if (atoms.isEmpty()) {
			throw new IllegalArgumentException("Cannot create a PatternElement from an empty list of patterns.");
		}

		if (atoms.size() == 1 && atoms.get(0) instanceof ParenthesizedPathPatternAtom atom) {
			return atom.asPatternElement();
		}

		List<PatternElement> patternElements = new ArrayList<>();
		NodeAtom lastNodeAtom = null;
		PathAtom lastPathAtom = null;
		ExposesRelationships<?> relationshipPattern = null;
		List<PatternElement> patternList = null;
		for (PatternAtom atom : atoms) {

			if (atom instanceof ParenthesizedPathPatternAtom specificAtom) {
				if (lastNodeAtom != null) {
					patternElements.add(lastNodeAtom.value());
				}
				if (relationshipPattern != null) {
					patternElements.add((PatternElement) relationshipPattern);
				}
				if (patternList != null) {
					patternElements.add(new PatternList(patternList));
				}
				lastNodeAtom = null;
				lastPathAtom = null;
				relationshipPattern = null;
				patternList = null;
				patternElements.add(specificAtom.asPatternElement());
			}
			else if (atom instanceof NodeAtom nodeAtom) {
				if (relationshipPattern != null) {
					relationshipPattern = lastPathAtom.asRelationshipBetween(relationshipPattern, nodeAtom,
							this.options.isAlwaysCreateRelationshipsLTR());
				}
				else if (lastNodeAtom == null) {
					lastNodeAtom = nodeAtom;
				}
				else {
					relationshipPattern = lastNodeAtom.value();
					lastNodeAtom = null;
					// Will be added to the pattern elements either on the occurrence of a
					// parenthesized pattern or
					// after iterating all atoms.
					relationshipPattern = lastPathAtom.asRelationshipBetween(relationshipPattern, nodeAtom,
							this.options.isAlwaysCreateRelationshipsLTR());
					if ((lastPathAtom.getDirection() == Relationship.Direction.RTL || patternList != null)
							&& this.options.isAlwaysCreateRelationshipsLTR()) {
						if (patternList == null) {
							patternList = new ArrayList<>();
						}
						patternList.add(((PatternElement) relationshipPattern));
						relationshipPattern = null;
						lastNodeAtom = nodeAtom;
					}
				}
			}
			else if (atom instanceof PathAtom pathAtom) {
				lastPathAtom = pathAtom;
			}
		}

		if (relationshipPattern == null && patternList != null && patternList.size() == 1
				&& patternList.get(0) instanceof RelationshipPattern singleListItem) {
			relationshipPattern = singleListItem;
			patternList = null;
		}

		if (relationshipPattern != null) {
			patternElements.add((PatternElement) relationshipPattern);
		}
		else if (patternList != null) {
			patternElements.add(new PatternList(patternList));
		}
		else if (lastNodeAtom != null) {
			patternElements.add(lastNodeAtom.value());
		}

		return (patternElements.size() == 1) ? patternElements.get(0) : new PatternJuxtaposition(patternElements);
	}

	PatternSelector anyPathSelector(String count, InputPosition countPosition, InputPosition position) {
		if (count != null) {
			throw new UnsupportedOperationException("ANY with k is not supported");
		}
		return PatternSelector.any();
	}

	PatternSelector allPathSelector(InputPosition position) {
		return PatternSelector.allShortest();
	}

	PatternSelector anyShortestPathSelector(String count, InputPosition countPosition, InputPosition position) {
		var k = 1;
		if (count != null) {
			k = Integer.parseInt(count);
		}
		return PatternSelector.shortestK(k);
	}

	PatternSelector allShortestPathSelector(InputPosition position) {
		return PatternSelector.allShortest();
	}

	PatternSelector shortestGroupsSelector(String count, InputPosition countPosition, InputPosition position) {
		var k = 1;
		if (count != null) {
			k = Integer.parseInt(count);
		}
		return PatternSelector.shortestKGroups(k);
	}

	private static Collection<Labels.Value> flatten(Labels labels) {

		var values = new LinkedHashSet<Labels.Value>();
		flatten0(labels, values);
		return values;
	}

	private static void flatten0(Labels l, java.util.Set<Labels.Value> values) {
		if (l == null) {
			return;
		}
		var current = l.getType();
		flatten0(l.getLhs(), values);
		if (current == Labels.Type.LEAF || (l.getLhs() == null && l.getRhs() == null
				&& EnumSet.of(Labels.Type.COLON_CONJUNCTION, Labels.Type.COLON_DISJUNCTION).contains(l.getType()))) {
			values.addAll(l.getValue());
		}
		flatten0(l.getRhs(), values);
	}

	NodeAtom nodePattern(InputPosition p, Expression v, Labels labels, Expression properties, Expression predicate) {

		Node node;
		if (labels == null) {
			node = Cypher.anyNode();
		}
		else if (labels.getType() == Labels.Type.COLON_CONJUNCTION
				|| (labels.getType() == Labels.Type.LEAF && labels.getValue() != null)) {
			var values = flatten(labels);

			List<String> staticLabels = new ArrayList<>();
			int dynamicLabelsCnt = 0;
			for (var value : values) {
				if (value.modifier() == Labels.Modifier.STATIC && value.visitable() instanceof NodeLabel nodeLabel) {
					staticLabels.add(nodeLabel.getValue());
				}
				else {
					++dynamicLabelsCnt;
				}
			}
			int labelsBeforeFilter = staticLabels.size();
			var newConjunctionRequired = dynamicLabelsCnt > 0;
			staticLabels = List
				.copyOf(this.options.getLabelFilter().apply(LabelParsedEventType.ON_NODE_PATTERN, staticLabels));

			if (newConjunctionRequired) {
				List<Labels.Value> newValues = new ArrayList<>();
				for (var value : values) {
					if (value.modifier() != Labels.Modifier.STATIC || value.visitable() instanceof NodeLabel nodeLabel
							&& staticLabels.contains(nodeLabel.getValue())) {
						newValues.add(value);
					}
				}
				node = Cypher.node(Labels.colonConjunction(newValues));
			}
			else if (staticLabels.isEmpty()) {
				if (labelsBeforeFilter > 0) {
					// The filter rejected every label. Widening to "any node" would
					// expose
					// strictly more data than the caller asked for.
					throw new IllegalArgumentException(
							"The configured label filter removed all labels from a node pattern; "
									+ "refusing to widen the pattern to match every node.");
				}
				node = Cypher.anyNode();
			}
			else {
				node = Cypher.node(staticLabels.get(0), staticLabels.subList(1, staticLabels.size()));
			}
		}
		else {
			boolean wasEmpty = labels.isEmpty();
			var newLabels = filterTree(labels, LabelParsedEventType.ON_NODE_PATTERN);
			if (!wasEmpty && newLabels.isEmpty()) {
				throw new IllegalArgumentException(
						"The configured label filter removed all labels from a node pattern; "
								+ "refusing to widen the pattern to match every node.");
			}
			node = Cypher.node(newLabels);
		}

		if (v != null) {
			node = node.named(assertSymbolicName(v));
		}
		if (properties != null) {
			node = node.withProperties((MapExpression) properties);
		}
		if (predicate != null) {
			node = (Node) node.where(predicate);
		}
		return new NodeAtom(node);
	}

	Labels filterTree(Labels node, LabelParsedEventType event) {
		if (node == null) {
			return null;
		}

		var lhs = filterTree(node.getLhs(), event);
		var rhs = filterTree(node.getRhs(), event);

		Labels newLabels = null;
		if (node.getType() == Labels.Type.LEAF) {
			var staticValues = node.getStaticValues();
			if (staticValues.isEmpty()) {
				return node;
			}
			var newValues = this.options.getLabelFilter().apply(event, staticValues).stream().distinct().toList();
			if (newValues.equals(List.copyOf(staticValues))) {
				return node;
			}
			return Cypher.allLabels(Cypher.literalOf(newValues));
		}
		else if (Cypher.node(lhs).toString().equals(Cypher.node(rhs).toString())) {
			return lhs;
		}
		else if (node.getType() == Labels.Type.COLON_CONJUNCTION) {
			newLabels = Labels.colonConjunction(java.util.List.of(new Labels.Value(Labels.Modifier.STATIC, lhs),
					new Labels.Value(Labels.Modifier.STATIC, rhs)));
		}
		else if (node.getType() == Labels.Type.COLON_DISJUNCTION) {
			newLabels = lhs.disjunctionWith(rhs);
		}
		else if (node.getType() == Labels.Type.DISJUNCTION) {
			newLabels = lhs.or(rhs);
		}
		else if (node.getType() == Labels.Type.CONJUNCTION) {
			newLabels = lhs.and(rhs);
		}

		return (newLabels != null) ? (node.isNegated() ? newLabels.negate() : newLabels) : node;
	}

	PathAtom relationshipPattern(InputPosition p, boolean left, boolean right, Expression v, Labels relTypes,
			PathLength pathLength, Expression properties, Expression predicate) {
		return PathAtom.of(assertSymbolicName(v), pathLength, left, right,
				computeFinalTypeList(TypeParsedEventType.ON_RELATIONSHIP_PATTERN, relTypes), (MapExpression) properties,
				relTypes != null && relTypes.isNegated(), predicate);
	}

	PathLength pathLength(InputPosition p, InputPosition pMin, InputPosition pMax, String minLength, String maxLength) {
		return PathLength.of(minLength, maxLength);
	}

	QuantifiedPathPattern.Quantifier intervalPathQuantifier(InputPosition p, InputPosition posLowerBound,
			InputPosition posUpperBound, String lowerBound, String upperBound) {

		return QuantifiedPathPattern.interval((lowerBound != null) ? Integer.parseInt(lowerBound) : null,
				(upperBound != null) ? Integer.parseInt(upperBound) : null);
	}

	QuantifiedPathPattern.Quantifier plusPathQuantifier(InputPosition p) {
		return QuantifiedPathPattern.plus();
	}

	QuantifiedPathPattern.Quantifier starPathQuantifier(InputPosition p) {
		return QuantifiedPathPattern.star();
	}

	PatternAtom parenthesizedPathPattern(InputPosition p, PatternElement internalPattern, Expression where,
			QuantifiedPathPattern.Quantifier pathPatternQuantifier) {
		return new ParenthesizedPathPatternAtom((RelationshipPattern) internalPattern, pathPatternQuantifier, where);
	}

	PatternAtom quantifiedRelationship(PathAtom rel, QuantifiedPathPattern.Quantifier pathPatternQuantifier) {
		return rel.withQuantifier(pathPatternQuantifier);
	}

	ClauseOrReturnFactory loadCsvClause(InputPosition p, boolean headers, Expression source, Expression v,
			String fieldTerminator) {

		isInstanceOf(StringLiteral.class, source,
				"Only string literals are supported as source for the LOAD CSV clause.");
		return new ClauseOrReturnFactory(
				Clauses.loadCSV(headers, (StringLiteral) source, assertSymbolicName(v), fieldTerminator));
	}

	ClauseOrReturnFactory foreachClause(InputPosition p, Expression v, Expression list,
			List<ClauseOrReturnFactory> objects) {
		return new ClauseOrReturnFactory(Clauses.forEach(assertSymbolicName(v), list,
				objects.stream().map(ClauseOrReturnFactory::toClause).toList()));
	}

	ClauseOrReturnFactory subqueryClause(InputPosition p, Statement subquery, boolean scopeAll, boolean hasScope,
			List<Expression> expressions, boolean optional) {
		if (optional) {
			throw new IllegalArgumentException("Cannot render optional subquery clause");
		}
		Clause clause;
		if (scopeAll) {
			clause = Clauses.callClauseImportingAll(subquery);
		}
		else if (hasScope) {
			var imports = new ArrayList<IdentifiableElement>(expressions.size());
			for (var expression : expressions) {
				if (!(expression instanceof IdentifiableElement identifiableElement)) {
					throw new IllegalArgumentException(
							"Only variables can be imported into subqueries, got " + expression.getClass().getName());
				}
				imports.add(identifiableElement);
			}
			clause = Clauses.callClauseImporting(subquery, imports);
		}
		else {
			clause = Clauses.callClause(subquery);
		}
		return new ClauseOrReturnFactory(clause);
	}

	Expression newVariable(InputPosition p, String name) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_VARIABLE, Cypher.name(name));
	}

	Parameter<?> newParameter(InputPosition p, Expression v) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_PARAMETER, parameterFromSymbolicName(v));
	}

	Parameter<?> newParameter(InputPosition p, String v) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_PARAMETER,
				parameterFromSymbolicName(Cypher.name(v)));
	}

	Parameter<?> parameterFromSymbolicName(Expression v) {
		var symbolicName = assertSymbolicName(v);
		if (symbolicName == null) {
			return Cypher.anonParameter(Cypher.literalNull());
		}

		var name = symbolicName.getValue();
		return this.options.getParameterValues().containsKey(name)
				? Cypher.parameter(name, this.options.getParameterValues().get(name)) : Cypher.parameter(name);
	}

	Expression newDouble(InputPosition p, String image) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL,
				Cypher.literalOf(Double.parseDouble(image)));
	}

	Expression newDecimalInteger(InputPosition p, String image, boolean negated) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL,
				Cypher.literalOf(Long.parseUnsignedLong(image) * (negated ? -1 : 1)));
	}

	Expression newHexInteger(InputPosition p, String image, boolean negated) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL,
				Cypher.literalOf(Long.parseUnsignedLong(image.replaceFirst("(?i)0x", ""), 16) * (negated ? -1 : 1)));
	}

	Expression newOctalInteger(InputPosition p, String image, boolean negated) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL,
				Cypher.literalOf(Long.parseUnsignedLong(image.replaceFirst("(?i)0o", ""), 8) * (negated ? -1 : 1)));
	}

	Expression newString(InputPosition start, InputPosition end, String image) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL, Cypher.literalOf(image));
	}

	Expression newTrueLiteral(InputPosition p) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL, Cypher.literalTrue());
	}

	Expression newFalseLiteral(InputPosition p) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL, Cypher.literalFalse());
	}

	Expression newInfinityLiteral(InputPosition p) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL, InfinityLiteral.INSTANCE);
	}

	Expression newNaNLiteral(InputPosition p) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL, NaNLiteral.INSTANCE);
	}

	Expression newNullLiteral(InputPosition p) {
		return applyCallbacksFor(ExpressionCreatedEventType.ON_NEW_LITERAL, Cypher.literalNull());
	}

	Expression listLiteral(InputPosition p, List<Expression> values) {
		return Cypher.listOf(values.toArray(new Expression[0]));
	}

	MapExpression mapLiteral(InputPosition p, List<StringPos> keys, List<Expression> values) {
		Object[] keysAndValues = new Object[keys.size() * 2];
		int i = 0;
		Iterator<Expression> valueIterator = values.iterator();
		for (StringPos key : keys) {
			keysAndValues[i++] = key.string();
			keysAndValues[i++] = valueIterator.next();
		}
		return this.options.isCreateSortedMaps() ? Cypher.sortedMapOf(keysAndValues) : Cypher.mapOf(keysAndValues);
	}

	Property property(Expression subject, StringPos propertyKeyName) {
		return subject.property(propertyKeyName.string());
	}

	Expression or(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.asCondition().or(rhs.asCondition());
	}

	Expression xor(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.asCondition().xor(rhs.asCondition());
	}

	Expression and(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.asCondition().and(rhs.asCondition());
	}

	Labels labelConjunction(InputPosition p, Labels lhs, Labels rhs, boolean containsIs) {

		return lhs.and(rhs);
	}

	Labels labelDisjunction(InputPosition p, Labels lhs, Labels rhs, boolean containsIs) {

		return lhs.or(rhs);
	}

	Labels labelNegation(InputPosition p, Labels e, boolean containsIs) {

		return e.negate();
	}

	Labels labelLeaf(InputPosition p, String e, EntityType entityType, boolean containsIs) {
		return Cypher.exactlyLabel(e);
	}

	Labels labelColonConjunction(InputPosition p, Labels lhs, Labels rhs, boolean containsIs) {
		return lhs.conjunctionWith(rhs);
	}

	Labels labelColonDisjunction(InputPosition p, Labels lhs, Labels rhs, boolean containsIs) {

		return lhs.disjunctionWith(rhs);
	}

	Expression labelExpressionPredicate(Expression subject, Labels exp) {

		if (!(subject instanceof SymbolicName symbolicName)) {
			throw new IllegalArgumentException(
					"Expected an symbolic name to create a label based expression predicate!");
		}

		return Cypher.hasLabelsOrType(symbolicName, exp);
	}

	Expression ands(List<Expression> exprs) {
		return exprs.stream().reduce(Cypher.noCondition(), (l, r) -> l.asCondition().and(r.asCondition()));
	}

	Expression not(InputPosition p, Expression e) {
		return e.asCondition().not();
	}

	Expression plus(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.add(rhs);
	}

	Expression minus(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.subtract(rhs);
	}

	Expression concatenate(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.concat(rhs);
	}

	Expression multiply(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.multiply(rhs);
	}

	Expression divide(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.divide(rhs);
	}

	Expression modulo(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.remainder(rhs);
	}

	Expression pow(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.pow(rhs);
	}

	Expression unaryPlus(InputPosition inputPosition, Expression expression) {
		return Cypher.plus(expression);
	}

	Expression unaryMinus(InputPosition inputPosition, Expression expression) {
		return Cypher.minus(expression);
	}

	Expression eq(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.eq(rhs);
	}

	Expression neq(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.ne(rhs);
	}

	Expression neq2(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.ne(rhs);
	}

	Expression lte(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.lte(rhs);
	}

	Expression gte(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.gte(rhs);
	}

	Expression lt(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.lt(rhs);
	}

	Expression gt(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.gt(rhs);
	}

	Expression regeq(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.matches(rhs);
	}

	Expression startsWith(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.startsWith(rhs);
	}

	Expression endsWith(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.endsWith(rhs);
	}

	Expression contains(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.contains(rhs);
	}

	Expression in(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.in(rhs);
	}

	Expression isBefore(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.isBefore(rhs);
	}

	Expression isAfter(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.isAfter(rhs);
	}

	Expression isSameInstant(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.isSameInstant(rhs);
	}

	Expression isSameRepresentation(InputPosition p, Expression lhs, Expression rhs) {
		return lhs.isSameRepresentation(rhs);
	}

	Expression isNull(InputPosition p, Expression e) {
		return e.isNull();
	}

	Expression isNotNull(InputPosition p, Expression e) {
		return e.isNotNull();
	}

	Expression listLookup(Expression list, Expression index) {
		return Cypher.valueAt(list, index);
	}

	Expression listSlice(InputPosition p, Expression list, Expression start, Expression end) {
		return Cypher.subList(list, start, end);
	}

	Expression newCountStar(InputPosition p) {
		return Cypher.count(Cypher.asterisk());
	}

	Expression functionInvocation(InputPosition p, InputPosition functionNamePosition, List<String> namespace,
			String name, boolean distinct, List<Expression> arguments, boolean calledFromUseClause) {

		String[] parts = new String[namespace.size() + 1];
		for (int i = 0; i < namespace.size(); i++) {
			parts[i] = namespace.get(i);
		}
		parts[parts.length - 1] = name;
		var expression = Cypher.call(parts).withArgs(arguments.toArray(Expression[]::new)).asFunction(distinct);
		return applyCallbacksFor(InvocationCreatedEventType.ON_INVOCATION, expression);
	}

	Expression listComprehension(InputPosition p, Expression v, Expression list, Expression where,
			Expression projection) {

		var in = Cypher.listWith(assertSymbolicName(v)).in(list);
		if (where != null) {
			var ongoingComprehension = in.where(where.asCondition());
			if (projection != null) {
				return ongoingComprehension.returning(projection);
			}
			return ongoingComprehension.returning();
		}
		return in.returning(projection);
	}

	Expression patternComprehension(InputPosition p, InputPosition relationshipPatternPosition, Expression v,
			PatternElement patternElement, Expression where, Expression projection) {

		PatternComprehension.OngoingDefinitionWithoutReturn ongoingDefinitionWithPattern;
		if (patternElement instanceof RelationshipPattern relationshipPattern) {
			if (v != null) {
				ongoingDefinitionWithPattern = Cypher
					.listBasedOn(Cypher.path(assertSymbolicName(v)).definedBy(relationshipPattern));
			}
			else {
				ongoingDefinitionWithPattern = Cypher.listBasedOn(relationshipPattern);
			}
		}
		else if (patternElement instanceof NamedPath namedPath) {
			ongoingDefinitionWithPattern = Cypher.listBasedOn(namedPath);
		}
		else {
			throw new IllegalArgumentException(
					"Cannot build a pattern comprehension around " + patternElement.getClass().getSimpleName());
		}
		if (where != null) {
			ongoingDefinitionWithPattern = ((PatternComprehension.OngoingDefinitionWithPattern) ongoingDefinitionWithPattern)
				.where(where.asCondition());
		}

		return ongoingDefinitionWithPattern.returning(projection);
	}

	Expression reduceExpression(InputPosition p, Expression acc, Expression accExpr, Expression v, Expression list,
			Expression innerExpr) {

		var variable = assertSymbolicName(v);
		if (variable == null) {
			throw new IllegalArgumentException("A variable to be reduced must be present.");
		}
		return Cypher.reduce(variable)
			.in(list)
			.map(innerExpr)
			.accumulateOn(assertSymbolicName(acc))
			.withInitialValueOf(accExpr);
	}

	Expression allExpression(InputPosition p, Expression v, Expression list, Expression where) {

		notNull(where, "all(...) requires a WHERE predicate");
		return Cypher.all(assertSymbolicName(v)).in(list).where(where.asCondition());
	}

	Expression anyExpression(InputPosition p, Expression v, Expression list, Expression where) {

		notNull(where, "any(...) requires a WHERE predicate");
		return Cypher.any(assertSymbolicName(v)).in(list).where(where.asCondition());
	}

	Expression noneExpression(InputPosition p, Expression v, Expression list, Expression where) {

		notNull(where, "none(...) requires a WHERE predicate");
		return Cypher.none(assertSymbolicName(v)).in(list).where(where.asCondition());
	}

	Expression singleExpression(InputPosition p, Expression v, Expression list, Expression where) {

		notNull(where, "single(...) requires a WHERE predicate");
		return Cypher.single(assertSymbolicName(v)).in(list).where(where.asCondition());
	}

	Expression trimFunction(InputPosition inputPosition, TrimSpecification parserTrimSpecification,
			Expression expression, Expression expression1) {

		var call = switch (parserTrimSpecification) {
			case BOTH -> Cypher.call("trim");
			case LEADING -> Cypher.call("ltrim");
			case TRAILING -> Cypher.call("rtrim");
		};
		return call
			.withArgs((expression != null) ? new Expression[] { expression1, expression }
					: new Expression[] { expression1 })
			.asFunction();
	}

	Expression patternExpression(InputPosition p, PatternElement patternElement) {

		if (patternElement instanceof ExpressionAsPatternElementWrapper wrapper) {
			return wrapper.getExpression();
		}

		if (patternElement instanceof RelationshipPattern relationshipPattern) {
			return new PatternElementAsExpressionWrapper(relationshipPattern);
		}

		throw new UnsupportedOperationException();
	}

	Expression existsExpression(InputPosition p, List<PatternElement> patternElements, Statement q, Where where) {

		if (q == null) {
			return Cypher.exists(patternElements, where);
		}
		else {
			return Cypher.exists(q);
		}
	}

	Expression countExpression(InputPosition p, List<PatternElement> patternElements, Statement q, Where where) {

		if (q == null) {
			return Cypher.count(patternElements, where);
		}
		else {
			return Cypher.count(q);
		}
	}

	Expression collectExpression(InputPosition inputPosition, Statement statement) {

		return Cypher.collect(statement);
	}

	Expression mapProjection(InputPosition p, Expression v, List<Expression> items) {
		return this.options.isCreateSortedMaps()
				? MapProjection.sorted(assertSymbolicName(v), items.toArray(new Object[0]))
				: MapProjection.create(assertSymbolicName(v), items.toArray(new Object[0]));
	}

	Expression mapProjectionLiteralEntry(StringPos property, Expression value) {
		return KeyValueMapEntry.create(property.string(), value);
	}

	Expression mapProjectionProperty(StringPos property) {
		return PropertyLookup.forName(property.string());
	}

	Expression mapProjectionVariable(Expression v) {
		return v;
	}

	Expression mapProjectionAll(InputPosition p) {
		return Cypher.asterisk();
	}

	Expression caseExpression(InputPosition p, List<Expression> whens, List<Expression> thens, Expression elze) {

		if (whens.size() != thens.size()) {
			throw new IllegalArgumentException("Cannot combine lists of whens with a different sized list of thens.");
		}

		Case aCase = Cypher.caseExpression();
		for (int i = 0; i < whens.size(); ++i) {
			aCase = aCase.when(whens.get(i)).then(thens.get(i));
		}
		return caseElse(aCase, elze);
	}

	Expression extendedCaseExpression(InputPosition p, Expression e, List<ExtendedWhen> whens, List<Expression> thens,
			Expression elze) {

		if (whens.size() != thens.size()) {
			throw new IllegalArgumentException("Cannot combine lists of whens with a different sized list of thens.");
		}

		Case aCase = Cypher.caseExpression(e);
		for (int i = 0; i < whens.size(); ++i) {
			var when = whens.get(i);
			Case.OngoingWhenThen ongoingWhenThen;
			if (when.operator() == null) {
				ongoingWhenThen = aCase.when(when.expression());
			}
			else if (when.expression() == null) {
				ongoingWhenThen = aCase.when(when.operator());
			}
			else {
				ongoingWhenThen = aCase.when(when.operator(), when.expression());
			}
			aCase = ongoingWhenThen.then(thens.get(i));
		}
		return caseElse(aCase, elze);
	}

	private static Expression caseElse(Case aCase, Expression elze) {
		if (elze != null && aCase instanceof Case.CaseEnding caseEnding) {
			return caseEnding.elseDefault(elze);
		}
		return aCase;
	}

	Where whereClause(InputPosition p, Expression optionalWhere) {

		return Where.from(optionalWhere);
	}

	ClauseOrReturnFactory orderBySkipLimitClause(InputPosition t, List<SortItem> order, InputPosition orderPos,
			Expression skip, InputPosition skipPos, Expression limit, InputPosition limitPos) {
		return new ClauseOrReturnFactory(Clauses.orderBy(order, skip, limit));
	}

	Labels dynamicLabelLeaf(InputPosition p, Expression e, EntityType entityType, boolean all, boolean containsIs) {
		if (all) {
			return Cypher.allLabels(e);
		}
		return Cypher.anyLabel(e);
	}

	/**
	 * A {@code WHEN} operand of an extended simple {@code CASE} expression.
	 *
	 * @param operator the operator comparing the subject of the case expression with the
	 * expression, {@literal null} for a plain {@code WHEN} operand
	 * @param expression the expression to compare with, {@literal null} for postfix
	 * operators
	 */
	record ExtendedWhen(Operator operator, Expression expression) {
	}

	/**
	 * A string and its position in the input.
	 *
	 * @param string the string value
	 * @param pos the position of the string
	 */
	record StringPos(String string, InputPosition pos) {
	}

	enum MergeActionType {

		OnCreate, OnMatch

	}

	enum HintIndexType {

		ANY, BTREE, TEXT, RANGE, POINT

	}

	enum TrimSpecification {

		BOTH, LEADING, TRAILING

	}

	static class PatternJuxtaposition extends TypedSubtree<PatternElement> implements PatternElement {

		PatternJuxtaposition(Collection<PatternElement> children) {
			super(children);
		}

		@Override
		public String separator() {
			return " ";
		}

	}

	static class PatternList extends TypedSubtree<PatternElement> implements PatternElement {

		PatternList(Collection<PatternElement> children) {
			super(children);
		}

	}

}
