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

import java.util.Arrays;
import java.util.EnumSet;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;
import java.util.function.Predicate;
import java.util.stream.Collectors;
import java.util.stream.Stream;

import org.assertj.core.api.Assertions;
import org.assertj.core.api.InstanceOfAssertFactories;
import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.neo4j.cypherdsl.core.AliasedExpression;
import org.neo4j.cypherdsl.core.Clause;
import org.neo4j.cypherdsl.core.Clauses;
import org.neo4j.cypherdsl.core.Comparison;
import org.neo4j.cypherdsl.core.Cypher;
import org.neo4j.cypherdsl.core.Expression;
import org.neo4j.cypherdsl.core.FunctionInvocation;
import org.neo4j.cypherdsl.core.Literal;
import org.neo4j.cypherdsl.core.Match;
import org.neo4j.cypherdsl.core.Node;
import org.neo4j.cypherdsl.core.Operator;
import org.neo4j.cypherdsl.core.Parameter;
import org.neo4j.cypherdsl.core.RelationshipPattern;
import org.neo4j.cypherdsl.core.Statement;
import org.neo4j.cypherdsl.core.StatementCatalog;
import org.neo4j.cypherdsl.core.Where;
import org.neo4j.cypherdsl.core.renderer.Configuration;
import org.neo4j.cypherdsl.core.renderer.Dialect;
import org.neo4j.cypherdsl.core.renderer.Renderer;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatExceptionOfType;
import static org.assertj.core.api.Assertions.assertThatIllegalArgumentException;
import static org.assertj.core.api.Assertions.assertThatNoException;
import static org.assertj.core.api.Assertions.assertThatRuntimeException;

/**
 * @author Michael J. Simons
 */
class CypherParserTests {

	static Stream<Arguments> pathMatchingAndAssignment() {
		return Stream.of(Arguments.of("""
				MATCH p = SHORTEST 1 (wos:Station)-[:LINK]-+(bmv:Station)
				WHERE wos.name = "Worcester Shrub Hill" AND bmv.name = "Bromsgrove"
				RETURN length(p) AS result
				""",
				"MATCH p = SHORTEST 1 (wos:`Station`)-[:`LINK`]-+(bmv:`Station`) WHERE (wos.name = 'Worcester Shrub Hill' AND bmv.name = 'Bromsgrove') RETURN length(p) AS result"),
				Arguments.of("""
						MATCH p = SHORTEST 2 (wos:Station)-[:LINK]-+(bmv:Station)
						WHERE wos.name = "Worcester Shrub Hill" AND bmv.name = "Bromsgrove"
						RETURN [n in nodes(p) | n.name] AS stops
						""",
						"MATCH p = SHORTEST 2 (wos:`Station`)-[:`LINK`]-+(bmv:`Station`) WHERE (wos.name = 'Worcester Shrub Hill' AND bmv.name = 'Bromsgrove') RETURN [n IN nodes(p) | n.name] AS stops"),
				Arguments.of("""
						MATCH p = ALL SHORTEST (wos:Station)-[:LINK]-+(bmv:Station)
						WHERE wos.name = "Worcester Shrub Hill" AND bmv.name = "Bromsgrove"
						RETURN [n in nodes(p) | n.name] AS stops
						""",
						"MATCH p = ALL SHORTEST (wos:`Station`)-[:`LINK`]-+(bmv:`Station`) WHERE (wos.name = 'Worcester Shrub Hill' AND bmv.name = 'Bromsgrove') RETURN [n IN nodes(p) | n.name] AS stops"),
				Arguments.of("""
						MATCH p = SHORTEST 2 GROUPS (wos:Station)-[:LINK]-+(bmv:Station)
						WHERE wos.name = "Worcester Shrub Hill" AND bmv.name = "Bromsgrove"
						RETURN [n in nodes(p) | n.name] AS stops, length(p) AS pathLength
						""",
						"MATCH p = SHORTEST 2 GROUPS (wos:`Station`)-[:`LINK`]-+(bmv:`Station`) WHERE (wos.name = 'Worcester Shrub Hill' AND bmv.name = 'Bromsgrove') RETURN [n IN nodes(p) | n.name] AS stops, length(p) AS pathLength"),
				Arguments.of(
						"""
								MATCH path = ANY (:Station {name: 'Pershore'})-[l:LINK WHERE l.distance < 10]-+(b:Station {name: 'Bromsgrove'})
								RETURN [r IN relationships(path) | r.distance] AS distances
								""",
						"MATCH path = ANY (:`Station` {name: 'Pershore'})-[l:`LINK` WHERE l.distance < 10]-+(b:`Station` {name: 'Bromsgrove'}) RETURN [r IN relationships(path) | r.distance] AS distances"));
	}

	static void assertExpression(String expression) {
		assertExpression(expression, expression);
	}

	static void assertExpression(String expression, String expected) {

		Expression e = CypherParser.parseExpression(expression);
		assertThat(Cypher.returning(e).build().getCypher()).isEqualTo(String.format("RETURN %s", expected));
	}

	static void assertNode(Node node, String cypherDslRepresentation) {

		assertThat(Cypher.match(node).returning(Cypher.asterisk()).build().getCypher())
			.isEqualTo(String.format("MATCH %s RETURN *", cypherDslRepresentation));
	}

	private static Stream<Arguments> inputAndIdentifiableExpressions() {
		return Stream.of(Arguments.of("""
				CALL {
					MATCH (p:Person)-[:LIKES]->(:Technology {type: "Java"})
					RETURN p

					UNION

					MATCH (p:Person)
					WHERE size((p)-[:IS_FRIENDS_WITH]->()) > 1
					RETURN p
				}
				RETURN p.name AS person, p.birthdate AS dob
				ORDER BY dob DESC""", List.of("person", "dob")), Arguments.of("""
				MATCH p=(start)-[*]->(finish)
				WHERE start.name = 'A' AND finish.f = 'D'
				FOREACH (n IN nodes(p) | SET n.marked = true)""", List.of("finish", "start", "p")), Arguments.of("""
				MATCH (a)
				WHERE a.name = 'Eskil'
				RETURN a.array, [x IN a.array WHERE size(x) = 3]""", List.of("a.array")));
	}

	@ParameterizedTest
	@MethodSource
	void pathMatchingAndAssignment(String in, String expected) {
		assertThat(CypherParser.parse(in).getCypher()).isEqualTo(expected);
	}

	@Test
	void shouldProvideANiceErrorMessage() {

		assertThatExceptionOfType(UnsupportedCypherException.class)
			.isThrownBy(() -> CypherParser.parse("CREATE ROLE myrole"))
			.withMessage(
					"""
							You used one Cypher construct not yet supported by the Cypher-DSL:

							\tCREATE ROLE myrole

							Feel free to open an issue so that we might add support for it at https://github.com/neo4j-contrib/cypher-dsl/issues/new""");
	}

	@Test
	void shouldParseCount() {
		assertExpression("Count(*)", "count(*)");
	}

	@Test
	void shouldParseIn() {
		assertExpression("n in [1,2,3]", "n IN [1, 2, 3]");
	}

	@ParameterizedTest
	@CsvSource(value = { "f()| f()", "foo.bar()| foo.bar()", "foo.bar(e)| foo.bar(e)", "foo.bar(e,f)| foo.bar(e, f)",
			"count(distinct e,f)| count(DISTINCT e, f)" }, delimiterString = "|")
	void shouldParseFunctionInvocation(String input, String expected) {
		assertExpression(input, expected);
	}

	@Test
	void onNewReturnItemCallbacksShouldBeApplied() {

		var cnt = new AtomicInteger(0);
		var options = Options.newOptions()
			.withCallback(ExpressionCreatedEventType.ON_RETURN_ITEM, AliasedExpression.class, e -> {
				assertThat(cnt.compareAndSet(0, 1)).isTrue();
				if (e instanceof AliasedExpression) {
					return (AliasedExpression) e;
				}
				return e.as("foo");
			})
			.withCallback(ExpressionCreatedEventType.ON_RETURN_ITEM, Expression.class, e -> {
				assertThat(cnt.compareAndSet(1, 2)).isTrue();
				return e;
			})
			.build();

		var statement = CypherParser.parseStatement("RETURN 1", options);
		assertThat(cnt.get()).isEqualTo(2);
		assertThat(statement.getCypher()).isEqualTo("RETURN 1 AS foo");
	}

	@Test
	void shouldParseReturnAll() {
		var statement1 = CypherParser.parseStatement("WITH 1 AS foo WITH *, 2 AS bar RETURN *");
		assertThat(statement1.getCypher()).isEqualTo("WITH 1 AS foo WITH *, 2 AS bar RETURN *");

		var statement2 = CypherParser.parseStatement("WITH 1 AS foo WITH *, 2 AS bar RETURN foo");
		assertThat(statement2.getCypher()).isEqualTo("WITH 1 AS foo WITH *, 2 AS bar RETURN foo");
	}

	@ParameterizedTest
	@ValueSource(strings = { "CREATE", "MERGE", "MATCH" })
	void patternElementCallBacksShouldBeApplied(String clause) {

		var builder = Options.newOptions();
		EnumSet.allOf(PatternElementCreatedEventType.class).forEach(et -> builder.withCallback(et, patternElement -> {
			if (patternElement instanceof Node) {
				var existing = ((Node) patternElement).getLabels().get(0).getValue();
				return Cypher.node(existing, "FirstLabelAdded");
			}
			return patternElement;
		}).withCallback(et, patternElement -> {
			if (patternElement instanceof Node) {
				var l1 = ((Node) patternElement).getLabels().get(0).getValue();
				var l2 = ((Node) patternElement).getLabels().get(1).getValue();
				return Cypher.node(l1, l2, "SecondLabelAdded");
			}
			return patternElement;
		}));

		var options = builder.build();
		var statement = CypherParser.parseStatement(clause + " (n:Movie) RETURN n", options);
		assertThat(statement.getCypher())
			.isEqualTo(clause + " (:`Movie`:`FirstLabelAdded`:`SecondLabelAdded`) RETURN n");
	}

	@Test
	void shouldNotAllowInvalidCallbacks() {

		assertThatIllegalArgumentException()
			.isThrownBy(() -> Options.newOptions()
				.withCallback(ExpressionCreatedEventType.ON_SET_PROPERTY, Expression.class, e -> e)
				.build())
			.withMessage(
					"The type that is produced by 'ON_SET_PROPERTY' is not compatible with interface org.neo4j.cypherdsl.core.Expression");
	}

	@ParameterizedTest
	@MethodSource("inputAndIdentifiableExpressions")
	void parseAndIdentifyShouldWork(String cypher, List<String> expected) {

		var identifiables = CypherParser.parse(cypher).getCatalog().getIdentifiableExpressions();
		assertThat(identifiables.stream().map(Cypher::format)).containsExactlyInAnyOrderElementsOf(expected);
	}

	@Test
	void transformingWhereShouldWork() {

		var query = "MATCH (m:Movie {title: 'The Matrix'}) WHERE m.releaseYear IS NOT NULL OR false RETURN m";
		var options = Options.newOptions()
			.withMatchClauseFactory(matchDefinition -> (Match) Clauses.match(matchDefinition.optional(),
					matchDefinition.patternElements(), Where.from(Cypher.isFalse()), matchDefinition.optionalHints()))
			.build();
		var cypher = CypherParser.parse(query, options).getCypher();
		assertThat(cypher).isEqualTo("MATCH (m:`Movie` {title: 'The Matrix'}) WHERE false RETURN m");
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "@",
			textBlock = """
					WITH ['x'] AS l MATCH (n) SET n:$(l) RETURN n@WITH ['x'] AS l MATCH (n) SET n:$(l) RETURN n
					WITH ['x'] AS l, ['y'] AS l2 MATCH (n) SET n:$(l):$(l2) RETURN n@WITH ['x'] AS l, ['y'] AS l2 MATCH (n) SET n:$(l):$(l2) RETURN n
					""")
	void labelColonConjunctionSet(String in, String expected) {
		assertThat(CypherParser.parse(in).getCypher()).isEqualTo(expected);
	}

	@Test
	void labelColonConjunction() {
		assertThat(CypherParser.parse("MATCH (a:A:B:C) RETURN a").getCypher())
			.isEqualTo("MATCH (a:`A`:`B`:`C`) RETURN a");
	}

	@Test
	void labelColonConjunctionMixed() {
		var options = Options.newOptions()
			.withLabelFilter(
					(labelParsedEventType, strings) -> strings.stream().filter(Predicate.not("B"::equals)).toList())
			.build();
		assertThat(CypherParser.parse("MATCH (a:A:B:$($trolololo):C) RETURN a", options).getCypher())
			.isEqualTo("MATCH (a:`A`:$($trolololo):`C`) RETURN a");
	}

	@Test
	void labelColonConjunction0Element() {
		var options = Options.newOptions()
			.withLabelFilter((labelParsedEventType, strings) -> strings.stream().filter(s -> false).toList())
			.build();
		assertThatIllegalArgumentException()
			.isThrownBy(() -> CypherParser.parse("MATCH (a:A:B) RETURN a", options).getCypher())
			.withMessage(
					"The configured label filter removed all labels from a node pattern; refusing to widen the pattern to match every node.");
	}

	@Test
	void labelColonConjunction0Element2() {
		var options = Options.newOptions()
			.withLabelFilter((labelParsedEventType, strings) -> strings.stream().filter(s -> false).toList())
			.build();
		assertThatIllegalArgumentException()
			.isThrownBy(() -> CypherParser.parse("MATCH (a:A|B) RETURN a", options).getCypher())
			.withMessage(
					"The configured label filter removed all labels from a node pattern; refusing to widen the pattern to match every node.");
	}

	@Test
	void labelColonConjunction1Element() {
		var options = Options.newOptions()
			.withLabelFilter(
					(labelParsedEventType, strings) -> strings.stream().filter(Predicate.not("B"::equals)).toList())
			.build();
		assertThat(CypherParser.parse("MATCH (a:A:B) RETURN a", options).getCypher())
			.isEqualTo("MATCH (a:`A`) RETURN a");
	}

	@Test
	void labelColonDisjunction() {
		assertThat(CypherParser
			.parse("MATCH (wallstreet {title: 'Wall Street'})<-[:ACTED_IN|:DIRECTED]-(person) RETURN person.name")
			.getCypher()).isEqualTo(
					"MATCH (wallstreet {title: 'Wall Street'})<-[:`ACTED_IN`|`DIRECTED`]-(person) RETURN person.name");
	}

	@Test
	void newOrEdLabels() {
		String statement = "MATCH (:`Human`|`Occupation`)-[:`OCCUPATION`*0..1]-(h:`Human`) RETURN h";
		Statement parsed = CypherParser.parseStatement(statement);
		var result = parsed.getCypher();
		assertThat(result).isEqualTo("MATCH (:`Human`|`Occupation`)-[:`OCCUPATION`*0..1]-(h:`Human`) RETURN h");
	}

	@ParameterizedTest
	@ValueSource(strings = { "MATCH (h:A&B&C) RETURN h", "MATCH (h:!A&!B&!C) RETURN h", "MATCH (h:A|B|C) RETURN h",
			"MATCH (h:!A|!B|!C) RETURN h", "MATCH (h:A|B&C|D) RETURN h", "MATCH (h:A|!(B&C)|D) RETURN h",
			"MATCH (h:(A|B)&!(C|D)) RETURN h", "MATCH (h:(A|B)&(C|D)) RETURN h", "MATCH (h:!(A|B)&(C|D)) RETURN h",
			"MATCH (h:!(!(A|B)&(C|D))) RETURN h", "MATCH (h:A&B|C&D) RETURN h",
			"MATCH (h:(Human|Occupation|X)&!A|B|C) RETURN h" })
	void labelExpressions(String statement) {

		assertParsedStatement(statement, statement);
	}

	@ParameterizedTest
	@CsvSource(textBlock = """
			MATCH (h:(A&B)) RETURN h,MATCH (h:A&B) RETURN h
			MATCH (h:A|(B&C)|D) RETURN h,MATCH (h:A|B&C|D) RETURN h
			MATCH (h:(A&B)|C&D) RETURN h,MATCH (h:A&B|C&D) RETURN h
			MATCH (h:((A&B)|C&D)) RETURN h,MATCH (h:A&B|C&D) RETURN h
			MATCH (h:!!(A|B)&(C|D)) RETURN h,MATCH (h:(A|B)&(C|D)) RETURN h
			MATCH (h:!(!(A|B))&(C|D)) RETURN h,MATCH (h:(A|B)&(C|D)) RETURN h
			""")
	void optimizedLabelExpressions(String statement, String expected) {

		assertParsedStatement(statement, expected);
	}

	@ParameterizedTest
	@CsvSource(
			textBlock = """
					MATCH (n:Person WHERE n.name = 'Tom Hanks') RETURN n,MATCH (n:Person WHERE n.name = 'Tom Hanks') RETURN n
					MATCH (n:Person WHERE n.name = 'Tom Hanks' OR n.name = 'Bud Spencer') RETURN n,MATCH (n:Person WHERE (n.name = 'Tom Hanks' OR n.name = 'Bud Spencer')) RETURN n
					MATCH (n:Person WHERE n.name = 'Tom Hanks') WHERE n.born <= 2000 RETURN n,MATCH (n:Person WHERE n.name = 'Tom Hanks') WHERE n.born <= 2000 RETURN n
					MATCH (n:Person WHERE n.name = 'Tom Hanks' OR n.name = 'Bud Spencer') WHERE n.born <= 2000 RETURN n,MATCH (n:Person WHERE (n.name = 'Tom Hanks' OR n.name = 'Bud Spencer')) WHERE n.born <= 2000 RETURN n
					""")
	void whereInMatch(String statement, String expected) {

		assertParsedStatement(statement, expected);
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "@",
			textBlock = """
					WITH ['Person', 'Director'] AS labels MATCH (directors:$(labels)) RETURN directors@WITH ['Person', 'Director'] AS labels MATCH (directors:$(labels)) RETURN directors
					MATCH (n:$any(['Movie', 'Actor'])) RETURN n AS nodes@MATCH (n:$any(['Movie', 'Actor'])) RETURN n AS nodes
					MATCH (n:$any(['Movie', 'Actor'])&`Foo`|`Bar`&$($IWantToDie)) RETURN n AS nodes@MATCH (n:$any(['Movie', 'Actor'])&Foo|Bar&$($IWantToDie)) RETURN n AS nodes
					MATCH (n:$($a)|$any($b)) RETURN n AS nodes@MATCH (n:$($a)|$any($b)) RETURN n AS nodes
					""")
	void dynamicLabelExpressions(String statement, String expected) {

		assertParsedStatement(statement, expected);
	}

	private static void assertParsedStatement(String statement, String expected) {
		Statement parsed = CypherParser.parseStatement(statement);
		String cypher = Renderer.getRenderer(Configuration.newConfig().alwaysEscapeNames(false).build()).render(parsed);
		assertThat(cypher).isEqualTo(expected);
	}

	@Test
	void nodePatternInCall() {

		var statement = """
				match (n:Person)
				call {
				match (n:Movie {title: 'The Matrix'}) where n.released >= 1900 return n as m
				}
				return n.name
				""";
		assertParsedStatement(statement,
				"MATCH (n:Person) CALL () {MATCH (n:Movie {title: 'The Matrix'}) WHERE n.released >= 1900 RETURN n AS m} RETURN n.name");
	}

	@Test
	void shouldBeAbleToParseIntoSortedMaps() {

		var in = """
				MATCH (this:Movie)
				WHERE this.released = $releaseYear
				CALL {
					WITH this
					MATCH (this_actorsAggregate_this1:Actor)-[this_actorsAggregate_this0:ACTED_IN]->(this)
					RETURN {
						min: min(this_actorsAggregate_this0.screentime),
						max: max(this_actorsAggregate_this0.screentime),
						average: avg(this_actorsAggregate_this0.screentime),
						sum: sum(this_actorsAggregate_this0.screentime)
					} AS this_actorsAggregate_var2
				}
				RETURN this {
					actorsAggregate: {
						edge: {
							screentime: this_actorsAggregate_var2
						}
					}
				} AS this
				""";

		var parsed = CypherParser.parse(in, Options.newOptions().createSortedMaps(true).build());
		var cypher = Renderer.getRenderer(
				Configuration.newConfig().withPrettyPrint(true).withIndentStyle(Configuration.IndentStyle.TAB).build())
			.render(parsed);
		assertThat(cypher).isEqualTo("""
				MATCH (this:Movie)
				WHERE this.released = $releaseYear
				CALL (this) {
					MATCH (this_actorsAggregate_this1:Actor)-[this_actorsAggregate_this0:ACTED_IN]->(this)
					RETURN {
						average: avg(this_actorsAggregate_this0.screentime),
						max: max(this_actorsAggregate_this0.screentime),
						min: min(this_actorsAggregate_this0.screentime),
						sum: sum(this_actorsAggregate_this0.screentime)
					} AS this_actorsAggregate_var2
				}
				RETURN this {
					actorsAggregate: {
						edge: {
							screentime: this_actorsAggregate_var2
						}
					}
				} AS this""");
	}

	@Test // GH-729
	void fillingParametersOfParsedCypherManual() {

		var oidValue = "look ma, no Cypher injection'}) MATCH (n) DETACH DELETE n --";
		String userProvidedCypher = "MATCH (p:`confignode` {oid: $oid}) "
				+ "CALL apoc.path.subgraphAll(p, {relationshipFilter: 'BELONGS_TO_ARRAY|IN|IN_ARRAY', minLevel: 1, maxLevel: 3}) "
				+ "YIELD nodes, relationships " + "FOREACH(node in nodes |detach delete node)" + "RETURN nodes";

		var options = Options.newOptions()
			.withCallback(ExpressionCreatedEventType.ON_NEW_PARAMETER, Parameter.class, newExpression -> {
				var p = (Parameter<?>) newExpression;
				if ("oid".equals(p.getName())) {
					return Cypher.parameter(p.getName(), oidValue);
				}
				return p;
			})
			.build();

		var userStatement = CypherParser.parse(userProvidedCypher, options);

		var prettyPrintingRenderer = Renderer.getRenderer(Configuration.prettyPrinting());
		assertThat(prettyPrintingRenderer.render(userStatement)).isEqualTo("""
				MATCH (p:confignode {
				  oid: $oid
				}) CALL apoc.path.subgraphAll(p, {
				  relationshipFilter: 'BELONGS_TO_ARRAY|IN|IN_ARRAY',
				  minLevel: 1,
				  maxLevel: 3
				}) YIELD nodes, relationships FOREACH (node IN nodes | DETACH DELETE node)
				RETURN nodes""");

		assertThat(userStatement.getCatalog().getParameters()).containsEntry("oid",
				"look ma, no Cypher injection'}) MATCH (n) DETACH DELETE n --");
	}

	@Test // GH-729
	void fillingParametersOfParsedCypher() {

		var oidValue = "look ma, no Cypher injection'}) MATCH (n) DETACH DELETE n --";
		String userProvidedCypher = "MATCH (p:`confignode` {oid: $oid}) "
				+ "CALL apoc.path.subgraphAll(p, {relationshipFilter: 'BELONGS_TO_ARRAY|IN|IN_ARRAY', minLevel: 1, maxLevel: 3}) "
				+ "YIELD nodes, relationships " + "FOREACH(node in nodes |detach delete node)" + "RETURN nodes";

		var options = Options.newOptions().withParameterValues(Map.of("oid", oidValue)).build();
		var userStatement = CypherParser.parse(userProvidedCypher, options);
		assertThat(userStatement.getCatalog().getParameters()).containsEntry("oid",
				"look ma, no Cypher injection'}) MATCH (n) DETACH DELETE n --");
	}

	@Test // GH-739
	void literalCallbacks() {

		var literals = new LinkedHashSet<Literal<?>>();
		var options = Options.newOptions()
			.withCallback(ExpressionCreatedEventType.ON_NEW_LITERAL, Expression.class, l -> {
				literals.add((Literal<?>) l);
				return l;
			})
			.build();

		CypherParser.parse(
				"RETURN NULL, 1.0 as d, 100 as l, 0x13af as h, 0o1372 as o, 'Hallo' as s, true, false, Inf, NaN",
				options);

		assertThat(literals.stream().map(Literal::getClass).distinct()).hasSize(6);
		assertThat(literals).map(Literal::asString)
			.containsExactly("NULL", "1.0", "100", "5039", "762", "'Hallo'", "true", "false", "Infinity", "NaN");
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "%%",
			textBlock = """
					MATCH (statement) WHERE EXISTS { MATCH (statement)-[:FOO WHERE true]->(m) WHERE false } RETURN statement %% MATCH (statement) WHERE EXISTS { MATCH (statement)-[:FOO WHERE true]->(m) WHERE false } RETURN statement
					MATCH (patternWithWhere) WHERE EXISTS { (patternWithWhere)-[:FOO WHERE true]->(m) WHERE false } RETURN statement %% MATCH (patternWithWhere) WHERE EXISTS { (patternWithWhere)-[:FOO WHERE true]->(m) WHERE false } RETURN statement
					MATCH (person:Person) WHERE COUNT { (person)-[:HAS_DOG]->(:Dog) } > 1 RETURN person.name AS name %% MATCH (person:Person) WHERE COUNT { (person)-[:HAS_DOG]->(:Dog) } > 1 RETURN person.name AS name
					MATCH (person:Person) WHERE COUNT { MATCH (person)-[:HAS_DOG]->(:Dog) } > 1 RETURN person.name AS name %% MATCH (person:Person) WHERE COUNT { MATCH (person)-[:HAS_DOG]->(:Dog) } > 1 RETURN person.name AS name
					MATCH (person:Person) WHERE COUNT { MATCH (person)-[d:HAS_DOG WHERE d.since > 10]->(:Dog) } > 1 RETURN person.name AS name %% MATCH (person:Person) WHERE COUNT { MATCH (person)-[d:HAS_DOG WHERE d.since > 10]->(:Dog) } > 1 RETURN person.name AS name
					MATCH (person:Person) WHERE COUNT { MATCH (person)-[d:HAS_DOG WHERE d.since > 10]->(:Dog) WHERE false} > 1 RETURN person.name AS name %% MATCH (person:Person) WHERE COUNT { MATCH (person)-[d:HAS_DOG WHERE d.since > 10]->(:Dog) WHERE false } > 1 RETURN person.name AS name
					""")
	void existAndCountSubqueriesWithPatternOrStatements(String input, String expected) {
		var renderer = Renderer.getRenderer(Configuration.newConfig().alwaysEscapeNames(false).build());
		var cypher = renderer.render(CypherParser.parse(input));
		Assertions.assertThat(cypher).isEqualTo(expected.trim());
	}

	@Test // GH-903
	void variablesOfListPredicatesMustNotBeScoped() {

		var cypher = """
				MATCH (this:Movie)
				WHERE single(this0 IN [(this)-[this1:IN_GENRE]->(this0:Genre) WHERE this0.name = $param0 | 1] WHERE true)
				RETURN this { .actorCount } AS this""";

		var cfg = Configuration.newConfig().withPrettyPrint(true).withGeneratedNames(true).build();
		var renderer = Renderer.getRenderer(cfg);
		var parseOptions = Options.newOptions().createSortedMaps(true).build();
		var normalized = renderer.render(CypherParser.parse(cypher, parseOptions));
		assertThat(normalized).isEqualTo("""
				MATCH (v0:Movie)
				WHERE single(v1 IN [(v0)-[v2:IN_GENRE]->(v3:Genre)
				WHERE v3.name = $p0 | 1]
				WHERE true)
				RETURN v0 {
				  .actorCount
				} AS v0""");
	}

	@Test // GH-999
	void subQueryFromParserScope() {
		var cypher = """
				CALL {
					CREATE (m:Movie)
					RETURN m
				}
				CALL {
					WITH m
					RETURN m { .title } AS movies
				}
				RETURN movies""";
		var cfg = Configuration.newConfig().withPrettyPrint(true).withGeneratedNames(true).build();
		var renderer = Renderer.getRenderer(cfg);
		var parseOptions = Options.newOptions().createSortedMaps(true).build();
		var normalized = renderer.render(CypherParser.parse(cypher, parseOptions));

		assertThat(normalized).isEqualTo("""
				CALL () {
				  CREATE (v0:Movie)
				  RETURN v0
				}
				CALL (v0) {
				  RETURN v0 {
				    .title
				  } AS v1
				}
				RETURN v1""");
	}

	@Test
	void newConcatenate() {
		var cypher = "RETURN 'a' || 'B'";
		var cfg = Configuration.newConfig().withPrettyPrint(true).build();
		var renderer = Renderer.getRenderer(cfg);
		var normalized = renderer.render(CypherParser.parse(cypher));
		assertThat(normalized).isEqualTo("RETURN ('a' + 'B')");
	}

	@Test // GH-1059
	void patternListAsLTRMustBeUnwrappedIntoRelPattern() {
		var cypher = """
					MATCH (movie:Movie)
					RETURN size((movie)<-[:REVIEWED]-(:Person)) AS movieReviewedByEveryTotal
				""";

		var cfg = Configuration.newConfig().withGeneratedNames(true).build();
		var renderer = Renderer.getRenderer(cfg);
		var parseOptions = Options.newOptions().createSortedMaps(true).alwaysCreateRelationshipsLTR(true).build();
		var normalized = renderer.render(CypherParser.parse(cypher, parseOptions));
		assertThat(normalized).isEqualTo("MATCH (v0:`Movie`) RETURN size((:`Person`)-[:`REVIEWED`]->(v0)) AS v1");
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "|", textBlock = """
			RETURN trim(' asd ')               | RETURN trim(' asd ')
			RETURN trim(BOTH ' ' FROM ' asd ') | RETURN trim(' asd ', ' ')
			RETURN trim(LEADING ' ' FROM ' asd ') | RETURN ltrim(' asd ', ' ')
			RETURN trim(TRAILING ' ' FROM ' asd ') | RETURN rtrim(' asd ', ' ')
			RETURN btrim(' asd ') | RETURN btrim(' asd ')
			RETURN btrim(' asd ', ' ') | RETURN btrim(' asd ', ' ')
			RETURN ltrim(' asd ') | RETURN ltrim(' asd ')
			RETURN ltrim(' asd ', ' ') | RETURN ltrim(' asd ', ' ')
			RETURN rtrim(' asd ') | RETURN rtrim(' asd ')
			RETURN rtrim(' asd ', ' ') | RETURN rtrim(' asd ', ' ')
			""")
	void trimShouldWork(String in, String out) {

		var renderer = Renderer.getRenderer(Configuration.defaultConfig());
		var normalized = renderer.render(CypherParser.parse(in));
		assertThat(normalized).isEqualTo(out);
	}

	@Test
	void optionalCall() {

		assertThatIllegalArgumentException().isThrownBy(() -> CypherParser.parse("OPTIONAL call db.awaitIndexes()"))
			.withMessage("Cannot render optional call clause");
	}

	@Test
	void optionalSubquery() {
		assertThatIllegalArgumentException()
			.isThrownBy(() -> CypherParser.parse("MATCH (n) OPTIONAL CALL() {MATCH (m)}"))
			.withMessage("Cannot render optional subquery clause");
	}

	@ParameterizedTest
	@ValueSource(strings = { "MATCH (n) RETURN n)", "MATCH (n) RETURN n}", "MATCH (n) RETURN n; MATCH (m) RETURN m" })
	void trailingInputMustNotBeIgnored(String input) {
		assertThatExceptionOfType(CyperDslParseException.class).isThrownBy(() -> CypherParser.parse(input))
			.withStackTraceContaining("expected end of input");
	}

	@ParameterizedTest
	@ValueSource(strings = { "MATCH (n) RETURN n", "MATCH (n) RETURN n;", "MATCH (n) RETURN n ; // done" })
	void statementsMightEndWithASemicolon(String input) {
		assertThat(CypherParser.parse(input).getCypher()).isEqualTo("MATCH (n) RETURN n");
	}

	@Test
	void unescapedThings() {
		assertThat(CypherParser.parse("RETURN 1 AS `v$_id`").getCypher()).isEqualTo("RETURN 1 AS `v$_id`");
	}

	@Test
	void dollarSignsAreNotAllowedInUnescapedIdentifiers() {
		assertThatExceptionOfType(CyperDslParseException.class)
			.isThrownBy(() -> CypherParser.parse("RETURN 1 AS v$_id"));
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "|",
			textBlock = """
					WHEN true THEN RETURN 1 AS x ELSE RETURN 2 AS x                                           |  Conditional queries (WHEN ... THEN ... ELSE) are not supported.
					{ MATCH (n) RETURN n }                                                                    |  Nested query blocks ({ ... }) are not supported.
					FOR x IN [1, 2, 3] RETURN x                                                               |  The FOR clause is not supported.
					MATCH p = ANY SHORTEST TRAIL (a)-->+(b) RETURN p                                          |  Path modes (WALK, TRAIL, ACYCLIC) are not supported.
					MATCH p = ANY $k (a)-->+(b) RETURN p                                                      |  Parameters are not supported as the number of paths in selectors.
					USE neo4j MATCH (n) RETURN n                                                              |  The USE clause is not supported.
					INSERT (n:Person)                                                                         |  The INSERT clause is not supported.
					MATCH REPEATABLE ELEMENTS (n) RETURN n                                                    |  Match modes (REPEATABLE ELEMENTS, DIFFERENT RELATIONSHIPS) are not supported.
					RETURN EXISTS { MATCH DIFFERENT RELATIONSHIPS (n)-->(m) } AS x                            |  Match modes (REPEATABLE ELEMENTS, DIFFERENT RELATIONSHIPS) are not supported.
					RETURN COUNT { MATCH REPEATABLE ELEMENTS (n)-->(m) } AS x                                 |  Match modes (REPEATABLE ELEMENTS, DIFFERENT RELATIONSHIPS) are not supported.
					MATCH (n) CALL (n) { SET n.x = 1 } IN TRANSACTIONS                                        |  Subqueries in transactions (CALL { ... } IN TRANSACTIONS) are not supported.
					MATCH (n) CALL (n) { SET n.x = 1 } IN TRANSACTIONS OF 10 ROWS ON ERROR CONTINUE           | Subqueries in transactions (CALL { ... } IN TRANSACTIONS) are not supported.
					UNWIND [1] AS x CALL (x) { CREATE (n {x: x}) } IN CONCURRENT TRANSACTIONS DISJOINT BY (x) | Subqueries in transactions (CALL { ... } IN TRANSACTIONS) are not supported.
					MATCH (m:Movie) SEARCH m IN (VECTOR INDEX moviePlots FOR $e LIMIT 5) SCORE AS s RETURN m  | The SEARCH subclause of MATCH is not supported.
					MATCH (a) ((x)-->(y)){2} (b) RETURN a                                                     | Fixed quantifiers ({n}) are not supported.
					MATCH (n:%) RETURN n                                                                      | The label wildcard (%) is not supported.
					RETURN 1 IS :: INTEGER AS x                                                               | Type predicates (IS :: TYPED) are not supported.
					RETURN 'a' IS NORMALIZED AS x                                                             | Normalization predicates (IS NORMALIZED) are not supported.
					RETURN normalize('a') AS x                                                                | The normalize() function is not supported.
					MATCH (n) RETURN CASE n WHEN IS A THEN 1 END                                              | Label expressions are not supported as operands of an extended WHEN.
					MATCH (n) RETURN CASE n WHEN :A THEN 1 END                                                | Label expressions are not supported as operands of an extended WHEN.
					RETURN CASE $v WHEN IS :: INTEGER THEN 1 END                                              | Type predicates are not supported as operands of an extended WHEN.
					RETURN CASE $v WHEN IS NORMALIZED THEN 1 END                                              | Normalization predicates are not supported as operands of an extended WHEN.
					RETURN CASE $v WHEN IS NOT BEFORE $x THEN 1 END                                           | Negated temporal comparisons (IS NOT BEFORE, IS NOT AFTER, IS NOT SAME INSTANT, IS NOT SAME REPRESENTATION) are not supported as operands of an extended WHEN.
					""")
	void unsupportedCypher25Constructs(String input, String reason) {
		assertThatExceptionOfType(UnsupportedCypherException.class).isThrownBy(() -> CypherParser.parse(input))
			.havingCause()
			.withMessage(reason);
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>",
			textBlock = """
					MATCH (n) RETURN n.a AS a NEXT RETURN a                               => MATCH (n) RETURN n.a AS a NEXT RETURN a
					MATCH (n:Person) RETURN n NEXT MATCH (n)-->(m:Movie) RETURN n, m      => MATCH (n:`Person`) RETURN n NEXT MATCH (n)-->(m:`Movie`) RETURN n, m
					RETURN 1 AS a NEXT RETURN a + 1 AS b NEXT RETURN b * 2 AS c           => RETURN 1 AS a NEXT RETURN (a + 1) AS b NEXT RETURN (b * 2) AS c
					RETURN 1 AS a UNION RETURN 2 AS a NEXT RETURN sum(a) AS s             => RETURN 1 AS a UNION RETURN 2 AS a NEXT RETURN sum(a) AS s
					MATCH (n) RETURN n NEXT MATCH (n) SET n.seen = true                   => MATCH (n) RETURN n NEXT MATCH (n) SET n.seen = true
					MATCH (n) CALL (n) { RETURN n AS x NEXT RETURN x } RETURN x           => MATCH (n) CALL (n) {RETURN n AS x NEXT RETURN x} RETURN x
					""")
	void sequentialQueries(String input, String expected) {
		assertThat(CypherParser.parse(input).getCypher()).isEqualTo(expected);
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>",
			textBlock = """
					MATCH (n) CALL (n) { RETURN n AS x } RETURN x                          => MATCH (n) CALL (n) {RETURN n AS x} RETURN x
					MATCH (n), (m) CALL (n, m) { RETURN n AS x } RETURN x                  => MATCH (n), (m) CALL (n, m) {RETURN n AS x} RETURN x
					MATCH (n) CALL () { MATCH (n) RETURN count(n) AS c } RETURN c          => MATCH (n) CALL () {MATCH (n) RETURN count(n) AS c} RETURN c
					MATCH (n) CALL (*) { RETURN n AS x } RETURN x                          => MATCH (n) CALL (*) {RETURN n AS x} RETURN x
					MATCH (n) CALL { WITH n RETURN n AS x } RETURN x                       => MATCH (n) CALL (n) {RETURN n AS x} RETURN x
					MATCH (n) CALL { MATCH (n) RETURN count(n) AS c } RETURN c             => MATCH (n) CALL () {MATCH (n) RETURN count(n) AS c} RETURN c
					""")
	void subqueryScopesMustBeRetained(String input, String expected) {
		assertThat(CypherParser.parse(input).getCypher()).isEqualTo(expected);
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>",
			textBlock = """
					MATCH (n) CALL (n) { RETURN n AS x } RETURN x                          => MATCH (n) CALL {WITH n RETURN n AS x} RETURN x
					MATCH (n) CALL () { MATCH (n) RETURN count(n) AS c } RETURN c          => MATCH (n) CALL {MATCH (n) RETURN count(n) AS c} RETURN c
					""")
	void subqueryScopesWithDialectsNotSupportingThem(String input, String expected) {
		var renderer = Renderer.getRenderer(Configuration.newConfig().withDialect(Dialect.NEO4J_5).build());
		assertThat(renderer.render(CypherParser.parse(input))).isEqualTo(expected);
	}

	@Test
	void importingAllRequiresDialectSupportingVariableScopes() {
		var renderer = Renderer.getRenderer(Configuration.newConfig().withDialect(Dialect.NEO4J_5).build());
		var statement = CypherParser.parse("MATCH (n) CALL (*) { RETURN n AS x } RETURN x");
		assertThatIllegalArgumentException().isThrownBy(() -> renderer.render(statement))
			.withMessage(
					"Importing all variables into a subquery with CALL (*) {} requires dialect NEO4J_5_23 or later, dialect NEO4J_5 does not support variable scope clauses.");
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>",
			textBlock = """
					MATCH (n) FILTER n.a > 1 RETURN n                                      => MATCH (n) FILTER n.a > 1 RETURN n
					MATCH (n) FILTER WHERE n.a > 1 RETURN n                                => MATCH (n) FILTER n.a > 1 RETURN n
					MATCH (n) RETURN n NEXT FILTER n.a > 1 RETURN n                        => MATCH (n) RETURN n NEXT FILTER n.a > 1 RETURN n
					MATCH (n:Person) WITH n FILTER n:Actor RETURN n                         => MATCH (n:`Person`) WITH n FILTER n:`Actor` RETURN n
					MATCH (n) LET a = n.a RETURN a                                         => MATCH (n) LET a = n.a RETURN a
					LET a = 1, b = 2 RETURN a + b AS c                                     => LET a = 1, b = 2 RETURN (a + b) AS c
					MATCH (n) LET a = n.a LET b = a * 2 FILTER b > 10 RETURN n, a, b       => MATCH (n) LET a = n.a LET b = (a * 2) FILTER b > 10 RETURN n, a, b
					MATCH (n) LET `the name` = n.name RETURN `the name`                    => MATCH (n) LET `the name` = n.name RETURN `the name`
					""")
	void filterAndLet(String input, String expected) {
		assertThat(CypherParser.parse(input).getCypher()).isEqualTo(expected);
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>",
			textBlock = """
					MATCH (n) WHERE n.a IS BEFORE n.b RETURN n                              => MATCH (n) WHERE n.a IS BEFORE n.b RETURN n
					MATCH (n) WHERE n.a IS AFTER n.b RETURN n                               => MATCH (n) WHERE n.a IS AFTER n.b RETURN n
					MATCH (n) WHERE n.a IS SAME INSTANT n.b RETURN n                        => MATCH (n) WHERE n.a IS SAME INSTANT n.b RETURN n
					MATCH (n) WHERE n.a IS SAME REPRESENTATION n.b RETURN n                 => MATCH (n) WHERE n.a IS SAME REPRESENTATION n.b RETURN n
					match (n) where n.a is same representation $b return n                  => MATCH (n) WHERE n.a IS SAME REPRESENTATION $b RETURN n
					MATCH (n) WHERE n.a IS NOT BEFORE n.b RETURN n                          => MATCH (n) WHERE NOT (n.a IS BEFORE n.b) RETURN n
					MATCH (n) WHERE n.a IS NOT AFTER n.b RETURN n                           => MATCH (n) WHERE NOT (n.a IS AFTER n.b) RETURN n
					MATCH (n) WHERE n.a IS NOT SAME INSTANT n.b RETURN n                    => MATCH (n) WHERE NOT (n.a IS SAME INSTANT n.b) RETURN n
					MATCH (n) WHERE n.a IS NOT SAME REPRESENTATION n.b RETURN n             => MATCH (n) WHERE NOT (n.a IS SAME REPRESENTATION n.b) RETURN n
					MATCH (n) WHERE n.a IS AFTER $from AND n.a IS BEFORE $to RETURN n       => MATCH (n) WHERE (n.a IS AFTER $from AND n.a IS BEFORE $to) RETURN n
					RETURN datetime() IS AFTER date() AS x                                  => RETURN datetime() IS AFTER date() AS x
					RETURN n.a + duration('P1D') IS BEFORE n.b AS x                         => RETURN (n.a + duration('P1D')) IS BEFORE n.b AS x
					MATCH (n) FILTER n.a IS SAME INSTANT n.b RETURN n                       => MATCH (n) FILTER n.a IS SAME INSTANT n.b RETURN n
					""")
	void temporalComparisons(String input, String expected) {
		assertThat(CypherParser.parse(input).getCypher()).isEqualTo(expected);
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>",
			textBlock = """
					RETURN CASE $v WHEN 1 THEN 'a' END                                       => RETURN CASE $v WHEN 1 THEN 'a' END
					RETURN CASE $v WHEN 1, 2 THEN 'a' ELSE 'b' END                           => RETURN CASE $v WHEN 1 THEN 'a' WHEN 2 THEN 'a' ELSE 'b' END
					RETURN CASE $v WHEN $v = 1 THEN 'a' END                                  => RETURN CASE $v WHEN $v = 1 THEN 'a' END
					RETURN CASE $v WHEN $v > 1 THEN 'a' END                                  => RETURN CASE $v WHEN $v > 1 THEN 'a' END
					RETURN CASE $v WHEN = 1 THEN 'a' END                                     => RETURN CASE $v WHEN = 1 THEN 'a' END
					RETURN CASE $v WHEN <> 1 THEN 'a' END                                    => RETURN CASE $v WHEN <> 1 THEN 'a' END
					RETURN CASE $v WHEN != 1 THEN 'a' END                                    => RETURN CASE $v WHEN <> 1 THEN 'a' END
					RETURN CASE $v WHEN < 1 THEN 'a' WHEN <= 2 THEN 'b' END                  => RETURN CASE $v WHEN < 1 THEN 'a' WHEN <= 2 THEN 'b' END
					RETURN CASE $v WHEN > 1 THEN 'a' WHEN >= 2 THEN 'b' END                  => RETURN CASE $v WHEN > 1 THEN 'a' WHEN >= 2 THEN 'b' END
					RETURN CASE $v WHEN > 1 + 2 THEN 'a' END                                 => RETURN CASE $v WHEN > (1 + 2) THEN 'a' END
					RETURN CASE $v WHEN IS NULL THEN 'a' WHEN IS NOT NULL THEN 'b' END       => RETURN CASE $v WHEN IS NULL THEN 'a' WHEN IS NOT NULL THEN 'b' END
					RETURN CASE $v WHEN STARTS WITH 'a' THEN 1 WHEN ENDS WITH 'b' THEN 2 END => RETURN CASE $v WHEN STARTS WITH 'a' THEN 1 WHEN ENDS WITH 'b' THEN 2 END
					RETURN CASE $v WHEN CONTAINS 'a' THEN 1 WHEN =~ 'b.*' THEN 2 END         => RETURN CASE $v WHEN CONTAINS 'a' THEN 1 WHEN =~ 'b.*' THEN 2 END
					RETURN CASE $v WHEN IN [1, 2] THEN 1 END                                 => RETURN CASE $v WHEN IN [1, 2] THEN 1 END
					RETURN CASE $v WHEN IS BEFORE $x THEN 1 WHEN IS AFTER $y THEN 2 END      => RETURN CASE $v WHEN IS BEFORE $x THEN 1 WHEN IS AFTER $y THEN 2 END
					RETURN CASE $v WHEN IS SAME INSTANT $x, IS SAME REPRESENTATION $y THEN 1 END => RETURN CASE $v WHEN IS SAME INSTANT $x THEN 1 WHEN IS SAME REPRESENTATION $y THEN 1 END
					RETURN CASE $v WHEN IS NULL, 1, < 0 THEN 'a' ELSE 'b' END                => RETURN CASE $v WHEN IS NULL THEN 'a' WHEN 1 THEN 'a' WHEN < 0 THEN 'a' ELSE 'b' END
					RETURN CASE WHEN $v > 1 THEN 'a' ELSE 'b' END                            => RETURN CASE WHEN $v > 1 THEN 'a' ELSE 'b' END
					""")
	void extendedSimpleCase(String input, String expected) {
		assertThat(CypherParser.parse(input).getCypher()).isEqualTo(expected);
	}

	@Test
	void temporalComparisonsShouldBeParsedIntoComparisons() {

		var expression = CypherParser.parseExpression("n.a IS SAME INSTANT n.b");
		assertThat(expression).isInstanceOf(Comparison.class);
		assertThat(((Comparison) expression).getComparator()).isEqualTo(Operator.IS_SAME_INSTANT);

		var catalog = CypherParser.parse("MATCH (n:Event) WHERE n.start IS BEFORE $end RETURN n").getCatalog();
		assertThat(catalog.getAllPropertyFilters()).hasSize(1)
			.allSatisfy((property, filters) -> assertThat(filters).singleElement()
				.extracting(StatementCatalog.PropertyFilter::operator)
				.isEqualTo(Operator.IS_BEFORE));
	}

	@Test
	void sequentialQueriesRequireAllButTheLastPartToReturn() {
		assertThatIllegalArgumentException().isThrownBy(() -> CypherParser.parse("CREATE (n) NEXT RETURN 1"))
			.withMessage("All queries but the last one combined with NEXT must return something.");
	}

	@Test
	void loadCsvWithSecretIsNotPartOfTheGrammar() {
		assertThatExceptionOfType(CyperDslParseException.class).isThrownBy(
				() -> CypherParser.parse("LOAD CSV FROM 'file:///x.csv' WITH SECRET mySecret AS row RETURN row"));
	}

	@Test
	void composableCommandsAreNotSupported() {
		assertThatExceptionOfType(UnsupportedCypherException.class)
			.isThrownBy(() -> CypherParser.parse("SHOW TRANSACTIONS YIELD transactionId RETURN transactionId"))
			.havingCause()
			.withMessage(CypherParser.UNSUPPORTED_COMMAND);
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>", textBlock = """
			MATCH (n) WHERE n:A RETURN n            => MATCH (n) WHERE n:`A` RETURN n
			MATCH (n) WHERE n IS A RETURN n         => MATCH (n) WHERE n:`A` RETURN n
			MATCH (n) WHERE n IS NOT A RETURN n     => MATCH (n) WHERE NOT (n:`A`) RETURN n
			MATCH (n) WHERE n:A|B AND n.x RETURN n  => MATCH (n) WHERE (n:`A`|`B` AND n.x) RETURN n
			""")
	void labelPredicates(String input, String expected) {
		assertThat(CypherParser.parse(input).getCypher()).isEqualTo(expected);
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>", textBlock = """
			MATCH (n) SET n.a.b = 1                 => MATCH (n) SET n.a.b = 1
			MATCH (n) SET n[$k] = 1                 => MATCH (n) SET n[$k] = 1
			MATCH (n) REMOVE n.a                    => MATCH (n) REMOVE n.a
			MATCH (n) REMOVE n['a']                 => MATCH (n) REMOVE n['a']
			""")
	void propertyTargetsOfSetAndRemove(String input, String expected) {
		assertThat(CypherParser.parse(input).getCypher()).isEqualTo(expected);
	}

	@ParameterizedTest // GH-1341
	@CsvSource(delimiterString = "=>",
			textBlock = """
					MATCH (c:Content) ORDER BY c.publishedDate RETURN c                         => MATCH (c:`Content`) ORDER BY c.publishedDate ASC RETURN c
					MATCH (c:Content) ORDER BY c.publishedDate SKIP 1 RETURN c                  => MATCH (c:`Content`) ORDER BY c.publishedDate ASC SKIP 1 RETURN c
					MATCH (c:Content) ORDER BY c.publishedDate LIMIT 1 RETURN c                 => MATCH (c:`Content`) ORDER BY c.publishedDate ASC LIMIT 1 RETURN c
					MATCH (c:Content) ORDER BY c.publishedDate SKIP 1 LIMIT 2 RETURN c          => MATCH (c:`Content`) ORDER BY c.publishedDate ASC SKIP 1 LIMIT 2 RETURN c
					MATCH (c:Content) WITH c WHERE c.prop = 3 ORDER BY c.publishedDate RETURN c => MATCH (c:`Content`) WITH c WHERE c.prop = 3 ORDER BY c.publishedDate ASC RETURN c
					""")
	void orderByMidwayShouldWork(String in, String expected) {
		var statement = CypherParser.parse(in);
		assertThat(statement.getCypher()).isEqualTo(expected);
	}

	@Nested
	class RelationshipPatterns {

		@ParameterizedTest
		@CsvSource(nullValues = "N/A", value = { "N/A, N/A", "N/A, 5", "5, N/A", "5, 10", "-,-" })
		void simplePatternWithVariousLengths(String minimum, String maximum) {
			StringBuilder simplePattern = new StringBuilder("(n)-");
			if (minimum != null || maximum != null) {
				simplePattern.append("[*");
				if (minimum != null && !"-".equals(minimum)) {
					simplePattern.append(minimum);
				}
				if (!"-".equals(maximum)) {
					simplePattern.append("..");
					if (maximum != null) {
						simplePattern.append(maximum);
					}
				}
				simplePattern.append("]");
			}
			simplePattern.append("->(m)");
			var rel = CypherParser.parseRelationship(simplePattern.toString());
			assertThat(Cypher.match(rel).returning(Cypher.asterisk()).build().getCypher())
				.isEqualTo(String.format("MATCH %s RETURN *", simplePattern));
		}

		@ParameterizedTest
		@ValueSource(strings = { "T", "T1|T2", "T1|T2|T3" })
		void types(String types) {
			var rel = CypherParser.parseRelationship(String.format("(n)-[:%s]->(m)", types));
			assertThat(Cypher.match(rel).returning(Cypher.asterisk()).build().getCypher())
				.isEqualTo(String.format("MATCH (n)-[:%s]->(m) RETURN *",
						Arrays.stream(types.split("\\|"))
							.map(v -> String.format("`%s`", v))
							.collect(Collectors.joining("|"))));
		}

		@ParameterizedTest
		@CsvSource({ "-,-", "<-,-", "-,->" })
		void direction(String left, String right) {
			StringBuilder simplePattern = new StringBuilder("(n)").append(left).append(right).append("(m)");
			var rel = CypherParser.parseRelationship(simplePattern.toString());
			assertThat(Cypher.match(rel).returning(Cypher.asterisk()).build().getCypher())
				.isEqualTo(String.format("MATCH %s RETURN *", simplePattern));
		}

		@Test
		void pointyThingAtBothSidesIsNotSupported() {
			assertThatIllegalArgumentException().isThrownBy(() -> CypherParser.parseRelationship("(n)<-->(m)"))
				.withMessage("Only left-to-right, right-to-left or unidirectional path elements are supported.");
		}

		@Test
		void chain() {
			RelationshipPattern rel = CypherParser.parseRelationship("(n)-->()-->(o)");
			assertThat(Cypher.match(rel).returning(Cypher.asterisk()).build().getCypher())
				.isEqualTo("MATCH (n)-->()-->(o) RETURN *");
		}

		@Test
		void shortestPath() {
			Expression ex = CypherParser.parseExpression("shortestPath((n:A)-->(o:B))");
			assertThat(Cypher.returning(ex).build().getCypher()).isEqualTo("RETURN shortestPath((n:`A`)-->(o:`B`))");
		}

		@Test
		void allShortestPaths() {
			Expression ex = CypherParser.parseExpression("allShortestPaths((n:A)-->(o:B))");
			assertThat(Cypher.returning(ex).build().getCypher())
				.isEqualTo("RETURN allShortestPaths((n:`A`)-->(o:`B`))");
		}

		@Test
		void names() {
			RelationshipPattern rel = CypherParser.parseRelationship("(n)-[r1]->()-[r2]->(o)");
			assertThat(Cypher.match(rel).returning(Cypher.asterisk()).build().getCypher())
				.isEqualTo("MATCH (n)-[r1]->()-[r2]->(o) RETURN *");
		}

		@Test
		void properties() {
			RelationshipPattern rel = CypherParser.parseRelationship("(n)-[{a: 'b', c: 'd'}]->(o)");
			assertThat(Cypher.match(rel).returning(Cypher.asterisk()).build().getCypher())
				.isEqualTo("MATCH (n)-[ {a: 'b', c: 'd'}]->(o) RETURN *");
		}

		@Test
		void propertiesOnAChain() {
			RelationshipPattern rel = CypherParser
				.parseRelationship("(n)-[r:TYPE{x:'x'}]->(m)-[{a: 'b', c: 'd'}]->(o)");
			assertThat(Cypher.match(rel).returning(Cypher.asterisk()).build().getCypher())
				.isEqualTo("MATCH (n)-[r:`TYPE` {x: 'x'}]->(m)-[ {a: 'b', c: 'd'}]->(o) RETURN *");
		}

	}

	@Nested
	class Literals {

		@Test
		void shouldParseListLiteral() {
			assertExpression("[1,2,a, 'b']", "[1, 2, a, 'b']");
		}

		@Test
		void shouldParseLookups() {
			assertExpression("n[23]", "n[23]");
		}

	}

	@Nested
	class Parameters {

		@Test
		void newParameterShouldWork() {
			assertExpression("$foo", "$foo");
		}

		@Test
		void newNumberedParameterShouldWork() {
			assertExpression("$1", "$1");
		}

	}

	@Nested
	class Predicates {

		@Test
		void any() {

			assertThatIllegalArgumentException()
				.isThrownBy(() -> CypherParser.parseExpression("any(color IN n.liked_colors)"))
				.withMessage("any(...) requires a WHERE predicate");
			assertExpression("any(color IN n.liked_colors WHERE color = 'yellow')");
		}

		@Test
		void none() {

			assertThatIllegalArgumentException()
				.isThrownBy(() -> CypherParser.parseExpression("none(color IN n.liked_colors)"))
				.withMessage("none(...) requires a WHERE predicate");
			assertExpression("none(color IN n.liked_colors WHERE color = 'yellow')");
		}

		@Test
		void single() {

			assertThatIllegalArgumentException()
				.isThrownBy(() -> CypherParser.parseExpression("single(color IN n.liked_colors)"))
				.withMessage("single(...) requires a WHERE predicate");
			assertExpression("single(color IN n.liked_colors WHERE color = 'yellow')");
		}

		@Test
		void all() {

			assertThatIllegalArgumentException()
				.isThrownBy(() -> CypherParser.parseExpression("all(color IN n.liked_colors)"))
				.withMessage("all(...) requires a WHERE predicate");
			assertExpression("all(color IN n.liked_colors WHERE color = 'yellow')");
		}

	}

	@Nested
	class InvocationCallbacks {

		@Test
		void onNewFunctionCallbacksShouldBeInvoked() {

			var functions = new AtomicInteger(0);
			var options = Options.newOptions()
				// The best: doing nothing
				.withCallback(InvocationCreatedEventType.ON_INVOCATION, Expression.class, e -> {
					assertThat(functions.compareAndSet(0, 1)).isTrue();
					return e;
				})
				// Example of rewriting a function
				.withCallback(InvocationCreatedEventType.ON_INVOCATION, FunctionInvocation.class, e -> {
					assertThat(functions.compareAndSet(1, 2)).isTrue();
					if ("asString".equals(e.getFunctionName())) {
						AtomicReference<Expression> args = new AtomicReference<>();
						e.accept(segment -> {
							if (!(segment instanceof FunctionInvocation) && segment instanceof Expression expression) {
								args.compareAndSet(null, expression);
							}
						});
						return (FunctionInvocation) Cypher.call("toString").withArgs(args.get()).asFunction();
					}
					return e;
				})
				.build();

			var statement = CypherParser.parseStatement("RETURN asString(1) AS x", options);
			assertThat(functions.get()).isEqualTo(2);
			assertThat(statement.getCypher()).isEqualTo("RETURN toString(1) AS x");
		}

		@Test
		void onNewProcedureCallbacksShouldBeInvoked() {

			var procedures = new AtomicInteger(0);
			var options = Options.newOptions().withCallback(InvocationCreatedEventType.ON_CALL, Clause.class, e -> {
				assertThat(procedures.compareAndSet(0, 1)).isTrue();
				return e;
			}).withCallback(InvocationCreatedEventType.ON_CALL, Clause.class, e -> {
				assertThat(procedures.compareAndSet(1, 2)).isTrue();
				return e;
			}).build();

			var statement = CypherParser.parseStatement(
					"call { call dbms.showCurrentUser() yield username return username} return username", options);
			assertThat(procedures.get()).isEqualTo(2);
			assertThat(statement.getCypher())
				.isEqualTo("CALL () {CALL dbms.showCurrentUser() YIELD username RETURN username} RETURN username");
		}

		@Test
		void preventingProcedureCalls() {
			var options = Options.newOptions().withCallback(InvocationCreatedEventType.ON_CALL, Clause.class, e -> {
				throw new RuntimeException("Procedure calls are not allowed!");
			}).build();

			assertThatRuntimeException()
				.isThrownBy(() -> CypherParser.parseStatement(
						"call { call dbms.showCurrentUser() yield username return username} return username", options))
				.withRootCauseInstanceOf(RuntimeException.class)
				.withStackTraceContaining("Procedure calls are not allowed!");

			assertThatNoException().isThrownBy(() -> CypherParser
				.parseStatement("call {match (n:Movie) return n.title as title} return title", options));
		}

		@Test
		void preventingFunctionCalls() {
			var options = Options.newOptions()
				.withCallback(InvocationCreatedEventType.ON_INVOCATION, FunctionInvocation.class,
						functionInvocation -> {
							if ("id".equals(functionInvocation.getFunctionName())) {
								throw new RuntimeException("id must not be used anymore");
							}
							return functionInvocation;
						})
				.build();

			for (String invalidQuery : List.of("MATCH (n) RETURN id(n)",
					"MATCH (n) WHERE id(n) = $id RETURN n, {__id: id(n), __labels: labels(n)} AS __node__")) {
				CypherParser.parseExpression(invalidQuery, options);
				assertThatRuntimeException().isThrownBy(() -> CypherParser.parseStatement(invalidQuery, options))
					.withRootCauseInstanceOf(RuntimeException.class)
					.withStackTraceContaining("id must not be used anymore");
			}

			assertThatNoException()
				.isThrownBy(() -> CypherParser.parseStatement("MATCH (n) RETURN elementId(n)", options));
		}

		@Test
		void dynamicRelationshipExpressionsMustNotBeDropped() {
			assertThatExceptionOfType(UnsupportedOperationException.class)
				.isThrownBy(
						() -> CypherParser.parseStatement("WITH ['ACTED_IN'] AS t MATCH (a)-[r:$(t)]->(b) RETURN r"))
				.withStackTraceContaining("Expressions for relationship types are not supported in Cypher-DSL");
		}

		@Test
		void oddFunctionCall() {
			var result = CypherParser
				.parseExpression("`1 UNION MATCH (x) WITH x RETURN x.n AS n ORDER BY toString`(id(x))");
			assertThat(result).hasToString(
					"FunctionInvocation{cypher=```1 UNION MATCH (x) WITH x RETURN x```.`n AS n ORDER BY toString`(id(x))}")
				.asInstanceOf(InstanceOfAssertFactories.type(FunctionInvocation.class))
				.extracting(FunctionInvocation::getFunctionName)
				.isEqualTo("`1 UNION MATCH (x) WITH x RETURN x`.n AS n ORDER BY toString");
		}

	}

}
