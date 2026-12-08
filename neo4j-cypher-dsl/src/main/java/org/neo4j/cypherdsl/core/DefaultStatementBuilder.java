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
package org.neo4j.cypherdsl.core;

import java.net.URI;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.EnumSet;
import java.util.List;
import java.util.Objects;
import java.util.Optional;
import java.util.function.Function;
import java.util.stream.Collectors;

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.StatementBuilder.BuildableMatchAndUpdate;
import org.neo4j.cypherdsl.core.StatementBuilder.BuildableOngoingMergeAction;
import org.neo4j.cypherdsl.core.StatementBuilder.OngoingMatchAndUpdate;
import org.neo4j.cypherdsl.core.StatementBuilder.OngoingMerge;
import org.neo4j.cypherdsl.core.StatementBuilder.OngoingReadingWithWhere;
import org.neo4j.cypherdsl.core.StatementBuilder.OngoingReadingWithoutWhere;
import org.neo4j.cypherdsl.core.StatementBuilder.OngoingReadingWithoutWhereWithSearch;
import org.neo4j.cypherdsl.core.StatementBuilder.OngoingUpdate;
import org.neo4j.cypherdsl.core.ast.Visitable;
import org.neo4j.cypherdsl.core.internal.ProcedureName;
import org.neo4j.cypherdsl.core.internal.YieldItems;
import org.neo4j.cypherdsl.core.utils.Assertions;

import static org.apiguardian.api.API.Status.INTERNAL;

/**
 * Default implementation of the {@link StatementBuilder} and related operations.
 * <p>
 * The builder is immutable: Each step returns a new instance and never changes the
 * instance it was invoked on. This holds true for all the intermediate builders that are
 * returned by the steps, too, so that any ongoing part of a statement can be safely
 * reused to derive several, independent statements from it.
 *
 * @author Michael J. Simons
 * @author Gerrit Meier
 * @author Romain Rossi
 * @since 1.0
 */
@API(status = INTERNAL, since = "2021.2.1")
class DefaultStatementBuilder implements StatementBuilder, OngoingUpdate, OngoingMerge, OngoingReadingWithWhere,
		OngoingReadingWithoutWhere, OngoingReadingWithoutWhereWithSearch, OngoingMatchAndUpdate,
		BuildableMatchAndUpdate, BuildableOngoingMergeAction, ExposesSubqueryCall.BuildableSubquery,
		StatementBuilder.VoidCall, StatementBuilder.Terminal {

	private static final EnumSet<UpdateType> MERGE_OR_CREATE = EnumSet.of(UpdateType.CREATE, UpdateType.MERGE);

	private static final EnumSet<UpdateType> SET = EnumSet.of(UpdateType.SET, UpdateType.MUTATE);

	/**
	 * Current list of reading or update clauses to be generated.
	 */
	private final List<Visitable> currentSinglePartElements;

	/**
	 * A list of already build withs.
	 */
	private final List<MultiPartElement> multiPartElements;

	/**
	 * The latest ongoing match.
	 */
	private final MatchBuilder currentOngoingMatch;

	/**
	 * The latest ongoing update to be built.
	 */
	private final UpdatingClauseBuilder currentOngoingUpdate;

	/**
	 * Default constructor. Builder can be preloaded with visitables.
	 * @param visitables a set of visitables. {@literal NULL} values will be skipped.
	 */
	DefaultStatementBuilder(Visitable... visitables) {

		this(appendAll(List.of(), visitables), List.of(), null, null);
	}

	/**
	 * A copy constructor.
	 * @param source the source
	 * @param visitables a set of additional visitables. {@literal NULL} values will be
	 * skipped.
	 */
	DefaultStatementBuilder(DefaultStatementBuilder source, Visitable... visitables) {

		this(appendAll(source.currentSinglePartElements, visitables), source.multiPartElements,
				source.currentOngoingMatch, source.currentOngoingUpdate);
	}

	private DefaultStatementBuilder(List<Visitable> currentSinglePartElements, List<MultiPartElement> multiPartElements,
			MatchBuilder currentOngoingMatch, UpdatingClauseBuilder currentOngoingUpdate) {

		this.currentSinglePartElements = currentSinglePartElements;
		this.multiPartElements = multiPartElements;
		this.currentOngoingMatch = currentOngoingMatch;
		this.currentOngoingUpdate = currentOngoingUpdate;
	}

	/**
	 * Creates a new, unmodifiable list containing all elements of {@code source} and the
	 * additional {@code element}.
	 * @param source the source list, won't be modified
	 * @param element the element to append
	 * @param <T> the type of the elements
	 * @return a new, unmodifiable list
	 */
	private static <T> List<T> append(List<T> source, T element) {

		List<T> result = new ArrayList<>(source.size() + 1);
		result.addAll(source);
		result.add(element);
		return Collections.unmodifiableList(result);
	}

	private static List<Visitable> appendAll(List<Visitable> source, Visitable... visitables) {

		List<Visitable> result = new ArrayList<>(source);
		for (Visitable visitable : visitables) {
			if (visitable != null) {
				result.add(visitable);
			}
		}
		return Collections.unmodifiableList(result);
	}

	/**
	 * Creates a builder for an UPDATE clause. The vargs is list of pattern or
	 * expressions. In case {@code updateType} is of {@link UpdateType#MERGE} or
	 * {@link UpdateType#CREATE} they will be treated as pattern, otherwise as expression.
	 * @param updateType the update type to create
	 * @param patternOrExpressions a list of pattern or expression
	 * @return ongoing builder
	 */
	private static UpdatingClauseBuilder getUpdatingClauseBuilder(UpdateType updateType,
			Visitable... patternOrExpressions) {

		boolean mergeOrCreate = MERGE_OR_CREATE.contains(updateType);
		String message = mergeOrCreate ? "At least one pattern is required."
				: "At least one modifying expressions is required.";
		Assertions.notNull(patternOrExpressions, message);
		Assertions.notEmpty(patternOrExpressions, message);

		if (mergeOrCreate) {
			final List<PatternElement> patternElements = Arrays.stream(patternOrExpressions)
				.map(PatternElement.class::cast)
				.toList();
			if (updateType == UpdateType.CREATE) {
				return new AbstractUpdatingClauseBuilder.CreateBuilder(patternElements);
			}
			else {
				return new AbstractUpdatingClauseBuilder.MergeBuilder(patternElements, List.of());
			}
		}
		else {
			List<Expression> expressions = Arrays.stream(patternOrExpressions).map(Expression.class::cast).toList();
			ExpressionList expressionList = new ExpressionList(
					SET.contains(updateType) ? prepareSetExpressions(updateType, expressions) : expressions);
			return switch (updateType) {
				case DETACH_DELETE -> () -> new Delete(expressionList, true);
				case DELETE -> () -> new Delete(expressionList, false);
				case SET, MUTATE -> () -> new Set(expressionList);
				case REMOVE -> () -> new Remove(expressionList);
				default -> throw new IllegalArgumentException("Unsupported update type " + updateType);
			};
		}
	}

	/**
	 * Utility method to prepare a list of expression to work with the set clause.
	 * @param updateType which kind of update is used while creating the {@literal SET}
	 * operation
	 * @param possibleSetOperations a mixed list of expressions (property and list
	 * operations)
	 * @return a reified list of expressions that all target properties
	 */
	private static List<Expression> prepareSetExpressions(UpdateType updateType,
			List<Expression> possibleSetOperations) {

		List<Expression> propertyOperations = new ArrayList<>();
		List<Expression> listOfExpressions = new ArrayList<>();

		for (Expression possibleSetOperation : possibleSetOperations) {
			if (possibleSetOperation instanceof Operation) {
				propertyOperations.add(possibleSetOperation);
			}
			else {
				listOfExpressions.add(possibleSetOperation);
			}
		}

		if (listOfExpressions.size() % 2 != 0) {
			throw new IllegalArgumentException("The list of expression to set must be even.");
		}

		if (updateType == UpdateType.SET) {

			for (int i = 0; i < listOfExpressions.size(); i += 2) {
				propertyOperations.add(Operations.set(listOfExpressions.get(i), listOfExpressions.get(i + 1)));
			}
		}
		else if (updateType == UpdateType.MUTATE) {

			if (!(listOfExpressions.isEmpty() || propertyOperations.isEmpty())) {
				throw new IllegalArgumentException(
						"A mutating SET must be build through a single operation or through a pair of expression, not both.");
			}

			if (listOfExpressions.isEmpty()) {
				for (Expression operation : propertyOperations) {
					if (((Operation) operation).getOperator() != Operator.MUTATE) {
						throw new IllegalArgumentException("Only property operations based on the " + Operator.MUTATE
								+ " are supported inside a mutating SET.");
					}
				}
			}
			else {
				for (int i = 0; i < listOfExpressions.size(); i += 2) {
					Expression rhs = listOfExpressions.get(i + 1);
					if (rhs instanceof Parameter) {
						propertyOperations.add(Operations.mutate(listOfExpressions.get(i), rhs));
					}
					else if (rhs instanceof MapExpression mapExpression) {
						propertyOperations.add(Operations.mutate(listOfExpressions.get(i), mapExpression));
					}
					else {
						throw new IllegalArgumentException(
								"A mutating SET operation can only be used with a named parameter or a map expression.");
					}
				}
			}
		}

		if (updateType != UpdateType.REMOVE && propertyOperations.stream()
			.anyMatch(e -> e instanceof Operation op && op.getOperator() == Operator.REMOVE_LABEL)) {
			throw new IllegalArgumentException("REMOVE operations are not supported in a SET clause");
		}
		return propertyOperations;
	}

	private static Collection<Expression> extractIdentifiablesFromReturnList(List<Expression> returnList) {
		return returnList.stream()
			.filter(IdentifiableElement.class::isInstance)
			.map(IdentifiableElement.class::cast)
			.map(IdentifiableElement::asExpression)
			.collect(Collectors.toSet());
	}

	private static List<Expression> validateElements(Collection<IdentifiableElement> elements) {

		Assertions.notNull(elements, Cypher.MESSAGES.getString(MessageKeys.ASSERTIONS_EXPRESSIONS_REQUIRED));
		var filteredElements = elements.stream()
			.filter(Objects::nonNull)
			.map(IdentifiableElement::asExpression)
			.toList();
		Assertions.isTrue(!filteredElements.isEmpty(),
				Cypher.MESSAGES.getString(MessageKeys.ASSERTIONS_AT_LEAST_ONE_EXPRESSION_REQUIRED));

		return filteredElements;
	}

	private static List<Expression> validateExpressions(Collection<? extends Expression> expressions) {

		Assertions.notNull(expressions, Cypher.MESSAGES.getString(MessageKeys.ASSERTIONS_EXPRESSIONS_REQUIRED));
		Assertions.isTrue(!expressions.isEmpty() && expressions.stream().noneMatch(Objects::isNull),
				Cypher.MESSAGES.getString(MessageKeys.ASSERTIONS_AT_LEAST_ONE_EXPRESSION_REQUIRED));

		return List.copyOf(expressions);
	}

	private DefaultStatementBuilder withCurrentOngoingMatch(MatchBuilder newOngoingMatch) {

		return new DefaultStatementBuilder(this.currentSinglePartElements, this.multiPartElements, newOngoingMatch,
				this.currentOngoingUpdate);
	}

	private DefaultStatementBuilder withCurrentOngoingUpdate(UpdatingClauseBuilder newOngoingUpdate) {

		return new DefaultStatementBuilder(this.currentSinglePartElements, this.multiPartElements,
				this.currentOngoingMatch, newOngoingUpdate);
	}

	private DefaultStatementBuilder addSinglePartElement(Visitable visitable) {

		return new DefaultStatementBuilder(append(this.currentSinglePartElements, visitable), this.multiPartElements,
				this.currentOngoingMatch, this.currentOngoingUpdate);
	}

	private MatchBuilder requireCurrentOngoingMatch() {

		if (this.currentOngoingMatch == null) {
			throw new IllegalStateException("No current match");
		}
		return this.currentOngoingMatch;
	}

	@Override
	public final OngoingReadingWithoutWhere match(boolean optional, PatternElement... pattern) {

		Assertions.notNull(pattern, "Patterns to match are required.");
		Assertions.notEmpty(pattern, "At least one pattern to match is required.");

		return this.closeCurrentOngoingMatch().withCurrentOngoingMatch(new MatchBuilder(optional, List.of(pattern)));
	}

	@Override
	public final OngoingUpdate create(PatternElement... pattern) {

		return update(UpdateType.CREATE, pattern);
	}

	@Override
	public final OngoingUpdate create(Collection<? extends PatternElement> pattern) {

		return create(pattern.toArray(new PatternElement[] {}));
	}

	@Override
	public final OngoingMerge merge(PatternElement... pattern) {

		return update(UpdateType.MERGE, pattern);
	}

	@Override
	public final OngoingMergeAction onCreate() {
		return ongoingOnAfterMerge(MergeAction.Type.ON_CREATE);
	}

	@Override
	public final OngoingMergeAction onMatch() {
		return ongoingOnAfterMerge(MergeAction.Type.ON_MATCH);
	}

	private OngoingMergeAction ongoingOnAfterMerge(MergeAction.Type type) {

		Assertions.notNull(this.currentOngoingUpdate, "MERGE must have been invoked before defining an event.");
		Assertions.isTrue(this.currentOngoingUpdate instanceof SupportsActionsOnTheUpdatingClause,
				"MERGE must have been invoked before defining an event.");
		SupportsActionsOnTheUpdatingClause ongoingMerge = (SupportsActionsOnTheUpdatingClause) this.currentOngoingUpdate;
		return new OngoingMergeAction() {

			@Override
			public BuildableOngoingMergeAction set(Node node, String... labels) {

				return this.set(Operations.set(node, labels));
			}

			@Override
			public BuildableOngoingMergeAction set(Node node, Collection<String> labels) {

				return this.set(Operations.set(node, labels.toArray(new String[0])));
			}

			@Override
			public BuildableOngoingMergeAction set(Node node, Labels labels) {

				return this.set(Operations.set(node, labels));
			}

			@Override
			public BuildableOngoingMergeAction mutate(Expression target, Expression properties) {
				return DefaultStatementBuilder.this
					.withCurrentOngoingUpdate(ongoingMerge.on(type, UpdateType.MUTATE, target, properties));
			}

			@Override
			public BuildableOngoingMergeAction set(Expression... expressions) {

				return DefaultStatementBuilder.this
					.withCurrentOngoingUpdate(ongoingMerge.on(type, UpdateType.SET, expressions));
			}

			@Override
			public BuildableOngoingMergeAction set(Collection<? extends Expression> expressions) {
				return set(expressions.toArray(new Expression[] {}));
			}
		};
	}

	@Override
	public final OngoingUnwind unwind(Expression expression) {

		return closeCurrentOngoingMatch().new DefaultOngoingUnwind(expression);
	}

	@Override
	public final OngoingReading filter(Condition condition) {

		Assertions.notNull(condition, "The condition to filter on is required.");
		return this.closeCurrentOngoingMatch()
			.closeCurrentOngoingUpdate()
			.addSinglePartElement(new FilterClause(condition));
	}

	@Override
	public final OngoingReading let(AliasedExpression... items) {

		Assertions.notNull(items, "At least one item to bind with LET is required.");
		return this.closeCurrentOngoingMatch()
			.closeCurrentOngoingUpdate()
			.addSinglePartElement(new LetClause(Arrays.asList(items)));
	}

	private DefaultStatementBuilder update(UpdateType updateType, Visitable[] pattern) {

		Assertions.notNull(pattern, "Patterns to create are required.");
		Assertions.notEmpty(pattern, "At least one pattern to create is required.");

		return startUpdate(getUpdatingClauseBuilder(updateType, pattern));
	}

	private DefaultStatementBuilder startUpdate(UpdatingClauseBuilder updatingClauseBuilder) {

		return this.closeCurrentOngoingMatch()
			.closeCurrentOngoingUpdate()
			.withCurrentOngoingUpdate(updatingClauseBuilder);
	}

	@Override
	public final OngoingReadingAndReturn returning(Collection<? extends Expression> elements) {

		return returning(false, elements);
	}

	@Override
	public final OngoingReadingAndReturn returningDistinct(Collection<? extends Expression> elements) {

		return returning(true, elements);
	}

	@Override
	public StatementBuilder.OngoingReadingAndReturn returningRaw(Expression rawExpression) {

		return new DefaultStatementWithReturnBuilder(true, false, Collections.singletonList(rawExpression),
				OrderBuilder.EMPTY);
	}

	private OngoingReadingAndReturn returning(boolean distinct, Collection<? extends Expression> elements) {

		return new DefaultStatementWithReturnBuilder(false, distinct, validateExpressions(elements),
				OrderBuilder.EMPTY);
	}

	@Override
	public final OrderableOngoingReadingAndWithWithoutWhere with(Collection<IdentifiableElement> elements) {
		return with(false, elements);
	}

	@Override
	public OrderableOngoingReadingAndWithWithoutWhere withDistinct(Collection<IdentifiableElement> elements) {
		return with(true, elements);
	}

	private OrderableOngoingReadingAndWithWithoutWhere with(boolean distinct,
			Collection<IdentifiableElement> elements) {

		return new DefaultStatementWithWithBuilder(distinct, validateElements(elements), ConditionBuilder.EMPTY,
				OrderBuilder.EMPTY);
	}

	@Override
	public final OngoingUpdate delete(Expression... expressions) {

		return update(UpdateType.DELETE, expressions);
	}

	@Override
	public final OngoingUpdate delete(Collection<? extends Expression> expressions) {

		return delete(expressions.toArray(new Expression[] {}));
	}

	@Override
	public final OngoingUpdate detachDelete(Expression... expressions) {

		return update(UpdateType.DETACH_DELETE, expressions);
	}

	@Override
	public final OngoingUpdate detachDelete(Collection<? extends Expression> expressions) {

		return detachDelete(expressions.toArray(new Expression[] {}));
	}

	@Override
	public final BuildableMatchAndUpdate set(Expression... expressions) {

		return startUpdate(getUpdatingClauseBuilder(UpdateType.SET, expressions));
	}

	@Override
	public final BuildableMatchAndUpdate set(Collection<? extends Expression> expressions) {

		return set(expressions.toArray(new Expression[] {}));
	}

	@Override
	public final BuildableMatchAndUpdate set(Node named, String... labels) {

		return startUpdate(getUpdatingClauseBuilder(UpdateType.SET, Operations.set(named, labels)));
	}

	@Override
	public final BuildableMatchAndUpdate set(Node named, Collection<String> labels) {

		return set(named, labels.toArray(new String[] {}));
	}

	@Override
	public BuildableMatchAndUpdate set(Node node, Labels labels) {

		return startUpdate(getUpdatingClauseBuilder(UpdateType.SET, Operations.set(node, labels)));
	}

	@Override
	public final BuildableMatchAndUpdate mutate(Expression target, Expression properties) {

		return startUpdate(getUpdatingClauseBuilder(UpdateType.MUTATE, Operations.mutate(target, properties)));
	}

	@Override
	public final BuildableMatchAndUpdate remove(Property... properties) {

		return startUpdate(getUpdatingClauseBuilder(UpdateType.REMOVE, properties));
	}

	@Override
	public final BuildableMatchAndUpdate remove(Collection<Property> properties) {

		return remove(properties.toArray(new Property[] {}));
	}

	@Override
	public final BuildableMatchAndUpdate remove(Node named, String... labels) {

		return startUpdate(getUpdatingClauseBuilder(UpdateType.REMOVE, Operations.remove(named, labels)));
	}

	@Override
	public final BuildableMatchAndUpdate remove(Node named, Collection<String> labels) {

		return remove(named, labels.toArray(new String[] {}));
	}

	@Override
	public BuildableMatchAndUpdate remove(Node node, Labels labels) {

		return startUpdate(getUpdatingClauseBuilder(UpdateType.REMOVE, Operations.remove(node, labels)));
	}

	@Override
	public final OngoingReadingWithWhere where(Condition newCondition) {

		if (this.currentOngoingMatch == null) {
			if (!this.currentSinglePartElements.isEmpty() && this.currentSinglePartElements
				.get(this.currentSinglePartElements.size() - 1) instanceof Subquery) {
				throw new IllegalArgumentException(
						"A CALL{} clause requires to WITH before you can add further conditions");
			}
			throw new IllegalArgumentException("Cannot adda WHERE clause at this point");
		}
		return withCurrentOngoingMatch(this.currentOngoingMatch
			.withConditionBuilder(this.currentOngoingMatch.conditionBuilder.where(newCondition)));
	}

	@Override
	public final OngoingReadingWithoutWhereWithSearch search(Search search) {

		return withCurrentOngoingMatch(requireCurrentOngoingMatch().withSearch(search));
	}

	@Override
	public final OngoingReadingWithWhere and(Condition additionalCondition) {

		MatchBuilder ongoingMatch = requireCurrentOngoingMatch();
		return withCurrentOngoingMatch(
				ongoingMatch.withConditionBuilder(ongoingMatch.conditionBuilder.and(additionalCondition)));
	}

	@Override
	public final OngoingReadingWithWhere or(Condition additionalCondition) {

		MatchBuilder ongoingMatch = requireCurrentOngoingMatch();
		return withCurrentOngoingMatch(
				ongoingMatch.withConditionBuilder(ongoingMatch.conditionBuilder.or(additionalCondition)));
	}

	@Override
	public Statement build() {

		return buildImpl(null);
	}

	final Statement buildImpl(Clause returnOrFinish) {

		SinglePartQuery singlePartQuery = SinglePartQuery.create(buildListOfVisitables(), returnOrFinish);

		if (this.multiPartElements.isEmpty()) {
			return singlePartQuery;
		}
		else {
			return MultiPartQuery.create(this.multiPartElements, singlePartQuery);
		}
	}

	private List<Visitable> buildListOfVisitables() {

		List<Visitable> visitables = new ArrayList<>(this.currentSinglePartElements);

		if (this.currentOngoingMatch != null) {
			visitables.add(this.currentOngoingMatch.buildMatch());
		}

		if (this.currentOngoingUpdate != null) {
			visitables.add(this.currentOngoingUpdate.build());
		}

		return visitables;
	}

	@SuppressWarnings("OptionalUsedAsFieldOrParameterType")
	final DefaultStatementBuilder addWith(Optional<With> optionalWith) {

		return optionalWith
			.map(with -> new DefaultStatementBuilder(List.of(),
					append(this.multiPartElements, new MultiPartElement(buildListOfVisitables(), with)), null, null))
			.orElse(this);
	}

	private DefaultStatementBuilder addUpdatingClause(UpdatingClause updatingClause) {

		// Close current match
		return closeCurrentOngoingMatch().addSinglePartElement(updatingClause);
	}

	@Override
	public BuildableSubquery call(Statement statement, IdentifiableElement... imports) {

		return this.closeCurrentOngoingMatch()
			.closeCurrentOngoingUpdate()
			.addSinglePartElement(Subquery.call(statement, imports));
	}

	@Override
	public BuildableSubquery callRawCypher(String rawCypher, Object... args) {

		return this.closeCurrentOngoingMatch()
			.closeCurrentOngoingUpdate()
			.addSinglePartElement(Subquery.raw(rawCypher, args));
	}

	@Override
	public BuildableSubquery callInTransactions(Statement statement, Integer rows, IdentifiableElement... imports) {

		return this.closeCurrentOngoingMatch()
			.closeCurrentOngoingUpdate()
			.addSinglePartElement(Subquery.call(statement, imports).inTransactionsOf(rows));
	}

	private DefaultStatementBuilder closeCurrentOngoingMatch() {
		if (this.currentOngoingMatch == null) {
			return this;
		}

		return new DefaultStatementBuilder(
				append(this.currentSinglePartElements, this.currentOngoingMatch.buildMatch()), this.multiPartElements,
				null, this.currentOngoingUpdate);
	}

	private DefaultStatementBuilder closeCurrentOngoingUpdate() {
		if (this.currentOngoingUpdate == null) {
			return this;
		}

		return new DefaultStatementBuilder(append(this.currentSinglePartElements, this.currentOngoingUpdate.build()),
				this.multiPartElements, this.currentOngoingMatch, null);
	}

	@Override
	public final Condition asCondition() {

		var matches = new ArrayList<Match>();
		if (!this.currentSinglePartElements.isEmpty()) {
			for (var visitable : this.currentSinglePartElements) {
				if (visitable instanceof Match match) {
					matches.add(match);
				}
			}
		}

		if (this.currentOngoingMatch != null) {
			matches.add(this.currentOngoingMatch.buildMatch());
		}

		if (matches.isEmpty()) {
			throw new IllegalArgumentException("Only MATCH statements can be used as existential subqueries.");
		}

		return ExistentialSubquery.exists(matches);
	}

	@Override
	public final OngoingReadingWithoutWhere usingIndex(Property... properties) {

		return withCurrentOngoingMatch(requireCurrentOngoingMatch().withHint(Hint.useIndexFor(false, properties)));
	}

	@Override
	public final OngoingReadingWithoutWhere usingIndexSeek(Property... properties) {

		return withCurrentOngoingMatch(requireCurrentOngoingMatch().withHint(Hint.useIndexFor(true, properties)));
	}

	@Override
	public final OngoingReadingWithoutWhere usingScan(Node node) {

		return withCurrentOngoingMatch(requireCurrentOngoingMatch().withHint(Hint.useScanFor(node)));
	}

	@Override
	public final OngoingReadingWithoutWhere usingJoinOn(SymbolicName... names) {

		return withCurrentOngoingMatch(requireCurrentOngoingMatch().withHint(Hint.useJoinOn(names)));
	}

	@Override
	public ForeachSourceStep foreach(SymbolicName variable) {

		return this.closeCurrentOngoingMatch().closeCurrentOngoingUpdate().new ForeachBuilder(variable, null);
	}

	@Override
	public Terminal finish() {
		return new DefaultStatementWithFinishBuilder();
	}

	@Override
	public InQueryCallBuilder call(String... namespaceAndProcedure) {

		Assertions.notEmpty(namespaceAndProcedure, "The procedure namespace and name must not be null or empty.");

		return closeCurrentOngoingMatch().new InQueryCallBuilder(ProcedureName.from(namespaceAndProcedure), null, null);
	}

	/**
	 * A private enum for distinguishing updating clauses.
	 */
	enum UpdateType {

		DELETE, DETACH_DELETE, SET, MUTATE, REMOVE, CREATE, MERGE

	}

	/**
	 * An immutable builder for {@link UpdatingClause updating clauses}.
	 */
	private interface UpdatingClauseBuilder {

		UpdatingClause build();

	}

	interface SupportsActionsOnTheUpdatingClause {

		/**
		 * Creates a new instance of this updating clause builder with the additional
		 * action.
		 * @param type the type of the action
		 * @param updateType the type of the update
		 * @param expressions the expressions of the update
		 * @return a new builder
		 */
		UpdatingClauseBuilder on(MergeAction.Type type, UpdateType updateType, Expression... expressions);

	}

	/**
	 * Infrastructure for building {@link UpdatingClause updating clauses}.
	 *
	 * @param <T> the type of the updating clause
	 */
	private abstract static class AbstractUpdatingClauseBuilder<T extends UpdatingClause>
			implements UpdatingClauseBuilder {

		protected final List<PatternElement> patternElements;

		AbstractUpdatingClauseBuilder(List<PatternElement> patternElements) {
			this.patternElements = List.copyOf(patternElements);
		}

		abstract Function<Pattern, T> getUpdatingClauseProvider();

		@Override
		public T build() {
			return getUpdatingClauseProvider().apply(Pattern.of(this.patternElements));
		}

		static final class CreateBuilder extends AbstractUpdatingClauseBuilder<Create> {

			CreateBuilder(List<PatternElement> patternElements) {
				super(patternElements);
			}

			@Override
			Function<Pattern, Create> getUpdatingClauseProvider() {
				return Create::new;
			}

		}

		static final class MergeBuilder extends AbstractUpdatingClauseBuilder<Merge>
				implements SupportsActionsOnTheUpdatingClause {

			private final List<MergeAction> mergeActions;

			MergeBuilder(List<PatternElement> patternElements, List<MergeAction> mergeActions) {
				super(patternElements);
				this.mergeActions = mergeActions;
			}

			@Override
			Function<Pattern, Merge> getUpdatingClauseProvider() {
				return pattern -> new Merge(pattern, this.mergeActions);
			}

			@Override
			public UpdatingClauseBuilder on(MergeAction.Type type, UpdateType updateType, Expression... expressions) {

				ExpressionList expressionList = new ExpressionList(
						prepareSetExpressions(updateType, Arrays.asList(expressions)));
				return new MergeBuilder(this.patternElements,
						append(this.mergeActions, MergeAction.of(type, new Set(expressionList))));
			}

		}

	}

	static final class MatchBuilder {

		private final boolean optional;

		private final List<PatternElement> patternList;

		private final List<Hint> hints;

		private final Search search;

		private final ConditionBuilder conditionBuilder;

		MatchBuilder(boolean optional, List<PatternElement> patternList) {
			this(optional, patternList, List.of(), null, ConditionBuilder.EMPTY);
		}

		private MatchBuilder(boolean optional, List<PatternElement> patternList, List<Hint> hints, Search search,
				ConditionBuilder conditionBuilder) {
			this.optional = optional;
			this.patternList = patternList;
			this.hints = hints;
			this.search = search;
			this.conditionBuilder = conditionBuilder;
		}

		MatchBuilder withHint(Hint hint) {
			return new MatchBuilder(this.optional, this.patternList, append(this.hints, hint), this.search,
					this.conditionBuilder);
		}

		MatchBuilder withSearch(Search newSearch) {
			return new MatchBuilder(this.optional, this.patternList, this.hints, newSearch, this.conditionBuilder);
		}

		MatchBuilder withConditionBuilder(ConditionBuilder newConditionBuilder) {
			return new MatchBuilder(this.optional, this.patternList, this.hints, this.search, newConditionBuilder);
		}

		Match buildMatch() {
			return (Match) Clauses.match(this.optional, this.patternList, this.search,
					Where.from(this.conditionBuilder.buildCondition().orElse(null)), this.hints);
		}

	}

	abstract static class AbstractCallBuilder {

		protected final ProcedureName procedureName;

		protected final Expression[] arguments;

		AbstractCallBuilder(ProcedureName procedureName, Expression[] arguments) {
			this.procedureName = procedureName;
			this.arguments = (arguments != null) ? arguments.clone() : null;
		}

		Arguments createArgumentList() {
			Arguments argumentsList = null;
			if (this.arguments != null && this.arguments.length > 0) {
				argumentsList = new Arguments(this.arguments);
			}
			return argumentsList;
		}

	}

	static final class StandaloneCallBuilder extends AbstractCallBuilder implements

			OngoingStandaloneCallWithoutArguments, OngoingStandaloneCallWithArguments {

		StandaloneCallBuilder(ProcedureName procedureName) {
			this(procedureName, null);
		}

		private StandaloneCallBuilder(ProcedureName procedureName, Expression[] arguments) {
			super(procedureName, arguments);
		}

		@Override
		public StandaloneCallBuilder withArgs(Expression... newArguments) {

			return new StandaloneCallBuilder(this.procedureName, newArguments);
		}

		@Override
		public OngoingStandaloneCallWithReturnFields yield(Asterisk asterisk) {

			return new YieldingStandaloneCallBuilder(this.procedureName, this.arguments,
					YieldItems.yieldAllOf(asterisk), null);
		}

		@Override
		public DefaultStatementBuilder.YieldingStandaloneCallBuilder yield(SymbolicName... resultFields) {

			return new YieldingStandaloneCallBuilder(this.procedureName, this.arguments,
					YieldItems.yieldAllOf(resultFields), null);
		}

		@Override
		public DefaultStatementBuilder.YieldingStandaloneCallBuilder yield(AliasedExpression... aliasedResultFields) {

			return new YieldingStandaloneCallBuilder(this.procedureName, this.arguments,
					YieldItems.yieldAllOf(aliasedResultFields), null);
		}

		@Override
		public Expression asFunction(boolean distinct) {

			if (super.arguments == null || super.arguments.length == 0) {
				return FunctionInvocation.create(this.procedureName::getQualifiedName);
			}
			if (distinct) {
				return FunctionInvocation.createDistinct(this.procedureName::getQualifiedName, super.arguments);
			}
			else {
				return FunctionInvocation.create(this.procedureName::getQualifiedName, super.arguments);
			}
		}

		@Override
		public VoidCall withoutResults() {
			return new DefaultStatementBuilder(this.build());
		}

		@Override
		public ProcedureCall build() {

			return ProcedureCallImpl.create(this.procedureName, createArgumentList(), null, null);
		}

	}

	static final class YieldingStandaloneCallBuilder extends AbstractCallBuilder
			implements ExposesWhere<StatementBuilder.OngoingReadingWithWhere>, ExposesReturning, ExposesFinish,
			OngoingStandaloneCallWithReturnFields {

		private final YieldItems yieldItems;

		private final DefaultStatementBuilder delegate;

		private YieldingStandaloneCallBuilder(ProcedureName procedureName, Expression[] arguments,
				YieldItems yieldItems, DefaultStatementBuilder delegate) {
			super(procedureName, arguments);
			this.yieldItems = yieldItems;
			this.delegate = delegate;
		}

		@Override
		public StatementBuilder.OngoingReadingAndReturn returning(Collection<? extends Expression> expressions) {

			return new DefaultStatementBuilder(this.buildCall()).returning(expressions);
		}

		@Override
		public StatementBuilder.OngoingReadingAndReturn returningDistinct(
				Collection<? extends Expression> expressions) {

			return new DefaultStatementBuilder(this.buildCall()).returningDistinct(expressions);
		}

		@Override
		public StatementBuilder.OngoingReadingAndReturn returningRaw(Expression rawExpression) {
			return new DefaultStatementBuilder(this.buildCall()).returningRaw(rawExpression);
		}

		@Override
		public StatementBuilder.OngoingReadingWithWhere where(Condition newCondition) {

			return new DefaultStatementBuilder(this.buildCall(ConditionBuilder.EMPTY.where(newCondition)));
		}

		@Override
		public StatementBuilder.OrderableOngoingReadingAndWithWithoutWhere with(
				Collection<IdentifiableElement> elements) {
			return new DefaultStatementBuilder(this.buildCall()).with(elements);
		}

		@Override
		public StatementBuilder.OrderableOngoingReadingAndWithWithoutWhere withDistinct(
				Collection<IdentifiableElement> elements) {
			return new DefaultStatementBuilder(this.buildCall()).withDistinct(elements);
		}

		@Override
		public BuildableSubquery call(Statement statement, IdentifiableElement... imports) {
			return new DefaultStatementBuilder(this.buildCall()).call(statement, imports);
		}

		@Override
		public BuildableSubquery callRawCypher(String rawCypher, Object... args) {
			return new DefaultStatementBuilder(this.buildCall()).callRawCypher(rawCypher, args);
		}

		@Override
		public BuildableSubquery callInTransactions(Statement statement, Integer rows, IdentifiableElement... imports) {
			return new DefaultStatementBuilder(this.buildCall()).callInTransactions(statement, rows, imports);
		}

		@Override
		public OngoingReading filter(Condition condition) {
			return new DefaultStatementBuilder(this.buildCall()).filter(condition);
		}

		@Override
		public OngoingReading let(AliasedExpression... items) {
			return new DefaultStatementBuilder(this.buildCall()).let(items);
		}

		@Override
		public Statement build() {

			return buildCall(ConditionBuilder.EMPTY);
		}

		Statement buildCall() {
			return build();
		}

		private Statement buildCall(ConditionBuilder conditionBuilder) {

			if (this.delegate != null) {
				return this.delegate.build();
			}

			return ProcedureCallImpl.create(this.procedureName, createArgumentList(), this.yieldItems,
					conditionBuilder.buildCondition().map(Where::new).orElse(null));
		}

		@Override
		public StatementBuilder.OngoingReadingWithoutWhere match(boolean optional, PatternElement... pattern) {
			return new DefaultStatementBuilder(this.buildCall()).match(optional, pattern);
		}

		@Override
		public ExposesAndThen<OngoingStandaloneCallWithReturnFields, Statement> andThen(Statement statement) {

			DefaultStatementBuilder newDelegate = (this.delegate != null) ? this.delegate
					: new DefaultStatementBuilder(this.buildCall());
			return new YieldingStandaloneCallBuilder(this.procedureName, this.arguments, this.yieldItems,
					newDelegate.addSinglePartElement(statement));
		}

		@Override
		public StatementBuilder.Terminal finish() {
			return new DefaultStatementBuilder(this.buildCall()).finish();
		}

	}

	// Static builder and support classes

	/**
	 * An immutable holder for a condition, each operation returns a new instance.
	 */
	static final class ConditionBuilder {

		static final ConditionBuilder EMPTY = new ConditionBuilder(null);

		private final Condition condition;

		private ConditionBuilder(Condition condition) {
			this.condition = condition;
		}

		ConditionBuilder where(Condition newCondition) {

			Assertions.notNull(newCondition, "The new condition must not be null.");
			return new ConditionBuilder(newCondition);
		}

		ConditionBuilder and(Condition additionalCondition) {

			return new ConditionBuilder(this.condition.and(additionalCondition));
		}

		ConditionBuilder or(Condition additionalCondition) {

			return new ConditionBuilder(this.condition.or(additionalCondition));
		}

		private boolean hasCondition() {
			return this.condition != null && (!(this.condition instanceof CompoundCondition compoundCondition)
					|| compoundCondition.hasConditions());
		}

		Optional<Condition> buildCondition() {
			return hasCondition() ? Optional.of(this.condition) : Optional.empty();
		}

	}

	/**
	 * An immutable holder for sort items, skip and limit, each operation returns a new
	 * instance.
	 */
	static final class OrderBuilder {

		static final OrderBuilder EMPTY = new OrderBuilder(List.of(), null, null, null);

		private final List<SortItem> sortItemList;

		private final SortItem lastSortItem;

		private final Skip skip;

		private final Limit limit;

		private OrderBuilder(List<SortItem> sortItemList, SortItem lastSortItem, Skip skip, Limit limit) {
			this.sortItemList = sortItemList;
			this.lastSortItem = lastSortItem;
			this.skip = skip;
			this.limit = limit;
		}

		OrderBuilder orderBy(SortItem... sortItem) {
			return orderBy(Arrays.asList(sortItem));
		}

		OrderBuilder orderBy(Collection<SortItem> sortItems) {
			if (sortItems == null) {
				return this;
			}
			List<SortItem> newSortItemList = new ArrayList<>(this.sortItemList);
			newSortItemList.addAll(sortItems);
			return new OrderBuilder(Collections.unmodifiableList(newSortItemList), this.lastSortItem, this.skip,
					this.limit);
		}

		OrderBuilder orderBy(Expression expression) {
			return new OrderBuilder(this.sortItemList, Cypher.sort(expression), this.skip, this.limit);
		}

		OrderBuilder and(Expression expression) {
			return orderBy(expression);
		}

		OrderBuilder descending() {
			return new OrderBuilder(append(this.sortItemList, this.lastSortItem.descending()), null, this.skip,
					this.limit);
		}

		OrderBuilder ascending() {
			return new OrderBuilder(append(this.sortItemList, this.lastSortItem.ascending()), null, this.skip,
					this.limit);
		}

		OrderBuilder skip(Expression expression) {
			if (expression == null) {
				return this;
			}
			return new OrderBuilder(this.sortItemList, this.lastSortItem, Skip.create(expression), this.limit);
		}

		OrderBuilder limit(Expression expression) {
			if (expression == null) {
				return this;
			}
			return new OrderBuilder(this.sortItemList, this.lastSortItem, this.skip, Limit.create(expression));
		}

		Optional<Order> buildOrder() {
			List<SortItem> sortItems = (this.lastSortItem != null) ? append(this.sortItemList, this.lastSortItem)
					: this.sortItemList;
			return sortItems.isEmpty() ? Optional.empty() : Optional.of(new Order(sortItems));
		}

		Skip getSkip() {
			return this.skip;
		}

		Limit getLimit() {
			return this.limit;
		}

	}

	final class ForeachBuilder implements ForeachSourceStep, ForeachUpdateStep {

		private final SymbolicName variable;

		private final Expression list;

		private ForeachBuilder(SymbolicName variable, Expression list) {
			this.variable = variable;
			this.list = list;
		}

		@Override
		public ForeachUpdateStep in(Expression newVariableList) {

			return new ForeachBuilder(this.variable, Objects.requireNonNull(newVariableList));
		}

		@Override
		public OngoingUpdate apply(UpdatingClause... updatingClauses) {
			if (Arrays.stream(updatingClauses).anyMatch(Foreach.class::isInstance)) {
				throw new IllegalArgumentException("FOREACH clauses may not be nested");
			}

			return DefaultStatementBuilder.this
				.addUpdatingClause(new Foreach(this.variable, this.list, Arrays.asList(updatingClauses)));
		}

	}

	final class DefaultStatementWithReturnBuilder
			implements OngoingReadingAndReturn, TerminalOngoingOrderDefinition, OngoingMatchAndReturnWithOrder {

		private final boolean rawReturn;

		private final boolean distinct;

		private final List<Expression> returnList;

		private final OrderBuilder orderBuilder;

		private DefaultStatementWithReturnBuilder(boolean rawReturn, boolean distinct, List<Expression> returnList,
				OrderBuilder orderBuilder) {
			this.rawReturn = rawReturn;
			this.distinct = distinct;
			this.returnList = returnList;
			this.orderBuilder = orderBuilder;
		}

		private DefaultStatementWithReturnBuilder withOrderBuilder(OrderBuilder newOrderBuilder) {
			return new DefaultStatementWithReturnBuilder(this.rawReturn, this.distinct, this.returnList,
					newOrderBuilder);
		}

		@Override
		public Collection<Expression> getIdentifiableExpressions() {
			return extractIdentifiablesFromReturnList(this.returnList);
		}

		@Override
		public OngoingMatchAndReturnWithOrder orderBy(SortItem... sortItem) {
			return withOrderBuilder(this.orderBuilder.orderBy(sortItem));
		}

		@Override
		public OngoingMatchAndReturnWithOrder orderBy(Collection<SortItem> sortItem) {
			return orderBy(sortItem.toArray(new SortItem[] {}));
		}

		@Override
		public TerminalOngoingOrderDefinition orderBy(Expression expression) {
			return withOrderBuilder(this.orderBuilder.orderBy(expression));
		}

		@Override
		public TerminalOngoingOrderDefinition and(Expression expression) {
			return withOrderBuilder(this.orderBuilder.and(expression));
		}

		@Override
		public DefaultStatementWithReturnBuilder descending() {
			return withOrderBuilder(this.orderBuilder.descending());
		}

		@Override
		public DefaultStatementWithReturnBuilder ascending() {
			return withOrderBuilder(this.orderBuilder.ascending());
		}

		@Override
		public OngoingReadingAndReturn skip(Number number) {
			return skip((number != null) ? new NumberLiteral(number) : null);
		}

		@Override
		public OngoingReadingAndReturn skip(Expression expression) {
			return withOrderBuilder(this.orderBuilder.skip(expression));
		}

		@Override
		public OngoingReadingAndReturn limit(Number number) {
			return limit((number != null) ? new NumberLiteral(number) : null);
		}

		@Override
		public OngoingReadingAndReturn limit(Expression expression) {
			return withOrderBuilder(this.orderBuilder.limit(expression));
		}

		@Override
		public ResultStatement build() {

			Return returning = Return.create(this.rawReturn, this.distinct, this.returnList, this.orderBuilder);
			return (ResultStatement) DefaultStatementBuilder.this.buildImpl(returning);
		}

	}

	final class DefaultStatementWithFinishBuilder implements Terminal {

		@Override
		public Statement build() {
			return DefaultStatementBuilder.this.buildImpl(Finish.create());
		}

	}

	/**
	 * Helper class aggregating a couple of interface, collecting conditions and returned
	 * objects.
	 */
	final class DefaultStatementWithWithBuilder implements OngoingOrderDefinition,
			OrderableOngoingReadingAndWithWithoutWhere, OrderableOngoingReadingAndWithWithWhere,
			OngoingReadingAndWithWithWhereAndOrder, OngoingReadingAndWithWithSkip {

		private final boolean distinct;

		private final List<Expression> returnList;

		private final ConditionBuilder conditionBuilder;

		private final OrderBuilder orderBuilder;

		private DefaultStatementWithWithBuilder(boolean distinct, List<Expression> returnList,
				ConditionBuilder conditionBuilder, OrderBuilder orderBuilder) {
			this.distinct = distinct;
			this.returnList = returnList;
			this.conditionBuilder = conditionBuilder;
			this.orderBuilder = orderBuilder;
		}

		private DefaultStatementWithWithBuilder withConditionBuilder(ConditionBuilder newConditionBuilder) {
			return new DefaultStatementWithWithBuilder(this.distinct, this.returnList, newConditionBuilder,
					this.orderBuilder);
		}

		private DefaultStatementWithWithBuilder withOrderBuilder(OrderBuilder newOrderBuilder) {
			return new DefaultStatementWithWithBuilder(this.distinct, this.returnList, this.conditionBuilder,
					newOrderBuilder);
		}

		private Optional<With> buildWith() {

			if (this.returnList.isEmpty()) {
				return Optional.empty();
			}

			ExpressionList returnItems = new ExpressionList(this.returnList);

			Where where = this.conditionBuilder.buildCondition().map(Where::new).orElse(null);

			return Optional.of(new With(this.distinct, returnItems, this.orderBuilder.buildOrder().orElse(null),
					this.orderBuilder.getSkip(), this.orderBuilder.getLimit(), where));
		}

		/**
		 * {@return a new statement builder with this with clause added}
		 */
		private DefaultStatementBuilder next() {
			return DefaultStatementBuilder.this.addWith(buildWith());
		}

		@Override
		public Collection<Expression> getIdentifiableExpressions() {
			return extractIdentifiablesFromReturnList(this.returnList);
		}

		@Override
		public OngoingReadingAndReturn returning(Collection<? extends Expression> expressions) {

			return next().returning(expressions);
		}

		@Override
		public OngoingReadingAndReturn returningDistinct(Collection<? extends Expression> expressions) {

			return next().returningDistinct(expressions);
		}

		@Override
		public OngoingReadingAndReturn returningRaw(Expression rawExpression) {
			return next().returningRaw(rawExpression);
		}

		@Override
		public OngoingUpdate delete(Expression... expressions) {

			return next().delete(expressions);
		}

		@Override
		public OngoingUpdate delete(Collection<? extends Expression> expressions) {

			return delete(expressions.toArray(new Expression[] {}));
		}

		@Override
		public OngoingUpdate detachDelete(Expression... expressions) {

			return next().detachDelete(expressions);
		}

		@Override
		public OngoingUpdate detachDelete(Collection<? extends Expression> expressions) {

			return detachDelete(expressions.toArray(new Expression[] {}));
		}

		@Override
		public BuildableMatchAndUpdate set(Expression... expressions) {

			return next().set(expressions);
		}

		@Override
		public BuildableMatchAndUpdate set(Collection<? extends Expression> expressions) {

			return set(expressions.toArray(new Expression[] {}));
		}

		@Override
		public BuildableMatchAndUpdate set(Node node, String... labels) {

			return next().set(node, labels);
		}

		@Override
		public BuildableMatchAndUpdate set(Node node, Collection<String> labels) {

			return set(node, labels.toArray(new String[] {}));
		}

		@Override
		public BuildableMatchAndUpdate set(Node node, Labels labels) {

			return next().set(node, labels);
		}

		@Override
		public BuildableMatchAndUpdate mutate(Expression target, Expression properties) {

			return next().mutate(target, properties);
		}

		@Override
		public BuildableMatchAndUpdate remove(Node node, String... labels) {

			return next().remove(node, labels);
		}

		@Override
		public BuildableMatchAndUpdate remove(Node node, Collection<String> labels) {

			return remove(node, labels.toArray(new String[] {}));
		}

		@Override
		public BuildableMatchAndUpdate remove(Node node, Labels labels) {

			return next().remove(node, labels);
		}

		@Override
		public BuildableMatchAndUpdate remove(Property... properties) {

			return next().remove(properties);
		}

		@Override
		public BuildableMatchAndUpdate remove(Collection<Property> properties) {

			return remove(properties.toArray(new Property[] {}));
		}

		@Override
		public OrderableOngoingReadingAndWithWithoutWhere with(Collection<IdentifiableElement> elements) {

			return next().with(elements);
		}

		@Override
		public OrderableOngoingReadingAndWithWithoutWhere withDistinct(Collection<IdentifiableElement> elements) {

			return next().withDistinct(elements);
		}

		@Override
		public OrderableOngoingReadingAndWithWithWhere where(Condition newCondition) {

			return withConditionBuilder(this.conditionBuilder.where(newCondition));
		}

		@Override
		public OrderableOngoingReadingAndWithWithWhere and(Condition additionalCondition) {

			return withConditionBuilder(this.conditionBuilder.and(additionalCondition));
		}

		@Override
		public OrderableOngoingReadingAndWithWithWhere or(Condition additionalCondition) {

			return withConditionBuilder(this.conditionBuilder.or(additionalCondition));
		}

		@Override
		public OngoingReadingWithoutWhere match(boolean optional, PatternElement... pattern) {

			return next().match(optional, pattern);
		}

		@Override
		public OngoingUpdate create(PatternElement... pattern) {

			return next().create(pattern);
		}

		@Override
		public OngoingUpdate create(Collection<? extends PatternElement> pattern) {

			return create(pattern.toArray(new PatternElement[] {}));
		}

		@Override
		public OngoingMerge merge(PatternElement... pattern) {

			return next().merge(pattern);
		}

		@Override
		public OngoingUnwind unwind(Expression expression) {

			return next().unwind(expression);
		}

		@Override
		public OngoingReading filter(Condition condition) {

			return next().filter(condition);
		}

		@Override
		public OngoingReading let(AliasedExpression... items) {

			return next().let(items);
		}

		@Override
		public BuildableSubquery call(Statement statement, IdentifiableElement... imports) {

			return next().call(statement, imports);
		}

		@Override
		public BuildableSubquery callRawCypher(String rawCypher, Object... args) {

			return next().callRawCypher(rawCypher, args);
		}

		@Override
		public BuildableSubquery callInTransactions(Statement statement, Integer rows, IdentifiableElement... imports) {
			return next().callInTransactions(statement, rows, imports);
		}

		@Override
		public InQueryCallBuilder call(String... namespaceAndProcedure) {

			return next().call(namespaceAndProcedure);
		}

		@Override
		public OrderableOngoingReadingAndWithWithWhere orderBy(SortItem... sortItem) {
			return withOrderBuilder(this.orderBuilder.orderBy(sortItem));
		}

		@Override
		public OrderableOngoingReadingAndWithWithWhere orderBy(Collection<SortItem> sortItem) {
			return orderBy(sortItem.toArray(new SortItem[] {}));
		}

		@Override
		public OngoingOrderDefinition orderBy(Expression expression) {
			return withOrderBuilder(this.orderBuilder.orderBy(expression));
		}

		@Override
		public OngoingOrderDefinition and(Expression expression) {
			return withOrderBuilder(this.orderBuilder.and(expression));
		}

		@Override
		public OngoingReadingAndWithWithWhereAndOrder descending() {
			return withOrderBuilder(this.orderBuilder.descending());
		}

		@Override
		public OngoingReadingAndWithWithWhereAndOrder ascending() {
			return withOrderBuilder(this.orderBuilder.ascending());
		}

		@Override
		public OngoingReadingAndWithWithSkip skip(Number number) {
			return skip((number != null) ? new NumberLiteral(number) : null);
		}

		@Override
		public OngoingReadingAndWithWithSkip skip(Expression expression) {
			return withOrderBuilder(this.orderBuilder.skip(expression));
		}

		@Override
		public OngoingReadingAndWith limit(Number number) {
			return limit((number != null) ? new NumberLiteral(number) : null);
		}

		@Override
		public OngoingReadingAndWith limit(Expression expression) {
			return withOrderBuilder(this.orderBuilder.limit(expression));
		}

		@Override
		public LoadCSVStatementBuilder.OngoingLoadCSV loadCSV(URI from, boolean withHeaders) {

			return new DefaultLoadCSVStatementBuilder.PrepareLoadCSVStatementImpl(from, withHeaders, next());
		}

		@Override
		public ForeachSourceStep foreach(SymbolicName variable) {

			return next().foreach(variable);
		}

		@Override
		public StatementBuilder.Terminal finish() {
			return next().finish();
		}

	}

	final class DefaultOngoingUnwind implements OngoingUnwind {

		private final Expression expressionToUnwind;

		private DefaultOngoingUnwind(Expression expressionToUnwind) {
			this.expressionToUnwind = expressionToUnwind;
		}

		@Override
		public OngoingReading as(String variable) {
			return DefaultStatementBuilder.this.addSinglePartElement(new Unwind(this.expressionToUnwind, variable));
		}

	}

	final class InQueryCallBuilder extends AbstractCallBuilder implements

			OngoingInQueryCallWithoutArguments, OngoingInQueryCallWithArguments, OngoingInQueryCallWithReturnFields {

		private final YieldItems yieldItems;

		private InQueryCallBuilder(ProcedureName procedureName, Expression[] arguments, YieldItems yieldItems) {
			super(procedureName, arguments);
			this.yieldItems = yieldItems;
		}

		private Statement buildCall(ConditionBuilder conditionBuilder) {

			return ProcedureCallImpl.create(this.procedureName, createArgumentList(), this.yieldItems,
					conditionBuilder.buildCondition().map(Where::new).orElse(null));
		}

		/**
		 * {@return a new statement builder with this call added}
		 */
		private DefaultStatementBuilder next() {
			return DefaultStatementBuilder.this.addSinglePartElement(buildCall(ConditionBuilder.EMPTY));
		}

		@Override
		public InQueryCallBuilder withArgs(Expression... newArguments) {

			return new InQueryCallBuilder(this.procedureName, newArguments, this.yieldItems);
		}

		@Override
		public InQueryCallBuilder yield(SymbolicName... resultFields) {

			return new InQueryCallBuilder(this.procedureName, this.arguments, YieldItems.yieldAllOf(resultFields));
		}

		@Override
		public InQueryCallBuilder yield(AliasedExpression... aliasedResultFields) {

			return new InQueryCallBuilder(this.procedureName, this.arguments,
					YieldItems.yieldAllOf(aliasedResultFields));
		}

		@Override
		public OngoingReadingWithWhere where(Condition newCondition) {

			return DefaultStatementBuilder.this
				.addSinglePartElement(buildCall(ConditionBuilder.EMPTY.where(newCondition)));
		}

		@Override
		public OngoingReadingAndReturn returning(Collection<? extends Expression> expressions) {

			return next().returning(expressions);
		}

		@Override
		public OngoingReadingAndReturn returningDistinct(Collection<? extends Expression> expressions) {

			return next().returningDistinct(expressions);
		}

		@Override
		public OngoingReadingAndReturn returningRaw(Expression rawExpression) {
			return next().returningRaw(rawExpression);
		}

		@Override
		public OrderableOngoingReadingAndWithWithoutWhere with(Collection<IdentifiableElement> elements) {

			return next().with(elements);
		}

		@Override
		public OrderableOngoingReadingAndWithWithoutWhere withDistinct(Collection<IdentifiableElement> elements) {

			return next().withDistinct(elements);
		}

		@Override
		public BuildableSubquery call(Statement statement, IdentifiableElement... imports) {

			return next().call(statement, imports);
		}

		@Override
		public BuildableSubquery callRawCypher(String rawCypher, Object... args) {

			return next().callRawCypher(rawCypher, args);
		}

		@Override
		public BuildableSubquery callInTransactions(Statement statement, Integer rows, IdentifiableElement... imports) {

			return next().callInTransactions(statement, rows, imports);
		}

		@Override
		public StatementBuilder.OngoingReadingWithoutWhere match(boolean optional, PatternElement... pattern) {

			return next().match(optional, pattern);
		}

		@Override
		public VoidCall withoutResults() {
			return next();
		}

		@Override
		public ForeachSourceStep foreach(SymbolicName variable) {
			return next().foreach(variable);
		}

		@Override
		public OngoingReading filter(Condition condition) {
			return next().filter(condition);
		}

		@Override
		public OngoingReading let(AliasedExpression... items) {
			return next().let(items);
		}

		@Override
		public StatementBuilder.Terminal finish() {
			return next().finish();
		}

	}

}
