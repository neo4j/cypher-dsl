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

import java.util.EnumSet;
import java.util.List;

import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.neo4j.cypherdsl.core.renderer.Configuration;
import org.neo4j.cypherdsl.core.renderer.Dialect;
import org.neo4j.cypherdsl.core.renderer.Renderer;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatIllegalArgumentException;

/**
 * Tests for sequential queries ({@code NEXT}).
 *
 * @author Michael J. Simons
 */
class SequentialQueryIT {

	private static final Renderer RENDERER = Renderer
		.getRenderer(Configuration.newConfig().withDialect(Dialect.NEO4J_2026).build());

	private final Node person = Cypher.node("Person").named("p");

	private final Node movie = Cypher.node("Movie").named("m");

	@Test
	void simpleSequentialQuery() {

		var statement = Cypher.next(Cypher.match(this.person).returning(this.person).build(),
				Cypher.match(this.person.relationshipTo(this.movie, "ACTED_IN")).returning(this.movie).build());

		assertThat(RENDERER.render(statement))
			.isEqualTo("MATCH (p:`Person`) RETURN p NEXT MATCH (p)-[:`ACTED_IN`]->(m:`Movie`) RETURN m");
	}

	@Test
	void onlyReturnedVariablesAreInScopeOfTheNextQuery() {

		var statement = Cypher.next(
				Cypher.match(this.person.relationshipTo(this.movie, "ACTED_IN")).returning(this.person).build(),
				Cypher.match(this.person.relationshipTo(this.movie, "DIRECTED"))
					.returning(this.person, this.movie)
					.build());

		assertThat(RENDERER.render(statement)).isEqualTo(
				"MATCH (p:`Person`)-[:`ACTED_IN`]->(m:`Movie`) RETURN p NEXT MATCH (p)-[:`DIRECTED`]->(m:`Movie`) RETURN p, m");
	}

	@Test
	void aliasesAreInScopeOfTheNextQuery() {

		var name = Cypher.name("name");
		var statement = Cypher.next(Cypher.match(this.person).returning(this.person.property("name").as(name)).build(),
				Cypher.unwind(Cypher.listOf(name)).as("x").returning(Cypher.name("x")).build());

		assertThat(RENDERER.render(statement))
			.isEqualTo("MATCH (p:`Person`) RETURN p.name AS name NEXT UNWIND [name] AS x RETURN x");
	}

	@Test
	void moreThanTwoParts() {

		var a = Cypher.name("a");
		var statement = Cypher.next(Cypher.returning(Cypher.literalOf(1).as(a)).build(),
				Cypher.with(a).returning(a.as("b")).build(), Cypher.returning(Cypher.name("b")).build());

		assertThat(RENDERER.render(statement)).isEqualTo("RETURN 1 AS a NEXT WITH a RETURN a AS b NEXT RETURN b");
	}

	@Test
	void sequentialQueriesAreFlattened() {

		var first = Cypher.returning(Cypher.literalOf(1).as("a")).build();
		var second = Cypher.returning(Cypher.literalOf(2).as("b")).build();
		var third = Cypher.returning(Cypher.literalOf(3).as("c")).build();

		var nested = Cypher.next(Cypher.next(first, second), third);
		var flat = Cypher.next(first, second, third);

		assertThat(RENDERER.render(nested)).isEqualTo(RENDERER.render(flat))
			.isEqualTo("RETURN 1 AS a NEXT RETURN 2 AS b NEXT RETURN 3 AS c");
	}

	@Test
	void unionsCanBeParts() {

		var union = Cypher.union(Cypher.match(this.person).returning(this.person).build(),
				Cypher.match(Cypher.node("Actor").named("p")).returning(Cypher.name("p")).build());
		var statement = Cypher.next(union, Cypher.returning(Cypher.count(Cypher.name("p"))).build());

		assertThat(RENDERER.render(statement))
			.isEqualTo("MATCH (p:`Person`) RETURN p UNION MATCH (p:`Actor`) RETURN p NEXT RETURN count(p)");
	}

	@Test
	void sequentialQueriesCannotBeUnionParts() {

		var statement = Cypher.next(Cypher.returning(Cypher.literalOf(1).as("a")).build(),
				Cypher.returning(Cypher.name("a")).build());
		var other = Cypher.returning(Cypher.literalOf(1).as("a")).build();

		assertThatIllegalArgumentException().isThrownBy(() -> Cypher.union(statement, other))
			.withMessage("Can only union single queries!");
	}

	@Test
	void lastPartMayUpdate() {

		var statement = Cypher.next(Cypher.match(this.person).returning(this.person).build(),
				Cypher.match(this.person).set(this.person.property("seen").to(Cypher.literalTrue())).build());

		assertThat(statement.doesReturnOrYield()).isFalse();
		assertThat(RENDERER.render(statement))
			.isEqualTo("MATCH (p:`Person`) RETURN p NEXT MATCH (p) SET p.seen = true");
	}

	@Test
	void doesReturnIfLastPartReturns() {

		var statement = Cypher.next(Cypher.match(this.person).returning(this.person).build(),
				Cypher.returning(this.person.getRequiredSymbolicName()).build());
		assertThat(statement.doesReturnOrYield()).isTrue();
	}

	@Test
	void canBeUsedInSubqueries() {

		var inner = Cypher.next(Cypher.match(this.person).returning(this.person).build(),
				Cypher.returning(Cypher.count(this.person.getRequiredSymbolicName()).as("cnt")).build());

		assertThat(RENDERER.render(Cypher.call(inner).returning(Cypher.name("cnt")).build()))
			.isEqualTo("CALL () {MATCH (p:`Person`) RETURN p NEXT RETURN count(p) AS cnt} RETURN cnt");
		assertThat(RENDERER.render(Cypher.returning(Cypher.collect(inner)).build()))
			.isEqualTo("RETURN COLLECT { MATCH (p:`Person`) RETURN p NEXT RETURN count(p) AS cnt }");
	}

	@Test
	void canBeDecoratedAsAWhole() {

		var statement = Cypher.next(Cypher.match(this.person).returning(this.person).build(),
				Cypher.returning(this.person.getRequiredSymbolicName()).build());

		assertThat(RENDERER.render(Cypher.use("movies", statement)))
			.isEqualTo("USE movies MATCH (p:`Person`) RETURN p NEXT RETURN p");
	}

	@Test
	void generatedNamesShouldBeConsistentAcrossParts() {

		var renderer = Renderer
			.getRenderer(Configuration.newConfig().withDialect(Dialect.NEO4J_2026).withGeneratedNames(true).build());
		var statement = Cypher.next(Cypher.match(this.person.relationshipTo(this.movie)).returning(this.person).build(),
				Cypher.match(this.person.relationshipTo(this.movie)).returning(this.person, this.movie).build());

		assertThat(renderer.render(statement))
			.isEqualTo("MATCH (v0:`Person`)-->(v1:`Movie`) RETURN v0 NEXT MATCH (v0)-->(v1:`Movie`) RETURN v0, v1");
	}

	@Test
	void catalogShouldContainAllParts() {

		var statement = Cypher.next(Cypher.match(this.person).returning(this.person).build(),
				Cypher.match(this.person.relationshipTo(this.movie, "ACTED_IN")).returning(this.movie).build());

		var catalog = statement.getCatalog();
		assertThat(catalog.getNodeLabels()).extracting(StatementCatalog.Token::value)
			.containsExactlyInAnyOrder("Person", "Movie");
		assertThat(catalog.getRelationshipTypes()).extracting(StatementCatalog.Token::value)
			.containsExactly("ACTED_IN");
	}

	@ParameterizedTest
	@EnumSource(Dialect.class)
	@SuppressWarnings("removal")
	void dialectsMustSupportCypher25(Dialect dialect) {

		var statement = Cypher.next(Cypher.match(this.person).returning(this.person).build(),
				Cypher.returning(this.person.getRequiredSymbolicName()).build());
		var renderer = Renderer.getRenderer(Configuration.newConfig().withDialect(dialect).build());

		if (EnumSet
			.of(Dialect.NEO4J_4, Dialect.NEO4J_5, Dialect.NEO4J_5_23, Dialect.NEO4J_5_26, Dialect.NEO4J_5_CYPHER_5)
			.contains(dialect)) {
			assertThatIllegalArgumentException().isThrownBy(() -> renderer.render(statement))
				.withMessage("NEXT is a Cypher 25 construct and cannot be rendered with dialect " + dialect.name()
						+ ", use NEO4J_2026, NEO4J_5_CYPHER_25 or NEO4J_5_DEFAULT_CYPHER instead.");
		}
		else {
			var expected = "MATCH (p:`Person`) RETURN p NEXT RETURN p";
			if (dialect == Dialect.NEO4J_5_CYPHER_25) {
				expected = "CYPHER 25 " + expected;
			}
			assertThat(renderer.render(statement)).isEqualTo(expected);
		}
	}

	@Test
	void defaultRenderingShouldWork() {

		var statement = Cypher.next(Cypher.match(this.person).returning(this.person).build(),
				Cypher.returning(this.person.getRequiredSymbolicName()).build());
		assertThat(statement.getCypher()).isEqualTo("MATCH (p:`Person`) RETURN p NEXT RETURN p");
	}

	@Nested
	class Validation {

		@Test
		void atLeastTwoQueriesAreRequired() {

			var statement = Cypher.returning(Cypher.literalOf(1)).build();
			assertThatIllegalArgumentException().isThrownBy(() -> Cypher.next(statement))
				.withMessage("At least two queries are needed.");
			assertThatIllegalArgumentException().isThrownBy(() -> Cypher.next(List.of()))
				.withMessage("At least two queries are needed.");
		}

		@Test
		void nullIsNotAllowed() {

			var statement = Cypher.returning(Cypher.literalOf(1)).build();
			assertThatIllegalArgumentException().isThrownBy(() -> Cypher.next(statement, null))
				.withMessage("Queries to be combined with NEXT must not be null.");
		}

		@Test
		void allButTheLastQueryMustReturn() {

			var updating = Cypher.create(SequentialQueryIT.this.person).build();
			var returning = Cypher.returning(Cypher.literalOf(1)).build();
			assertThatIllegalArgumentException().isThrownBy(() -> Cypher.next(updating, returning))
				.withMessage("All queries but the last one combined with NEXT must return something.");
		}

		@Test
		void decoratedQueriesCannotBeParts() {

			var used = Cypher.use("movies", Cypher.returning(Cypher.literalOf(1).as("a")).build());
			var returning = Cypher.returning(Cypher.name("a")).build();
			assertThatIllegalArgumentException().isThrownBy(() -> Cypher.next(used, returning))
				.withMessage(
						"Decorated queries (EXPLAIN, PROFILE or USE) cannot be combined with NEXT, decorate the combined query instead.");
		}

	}

}
