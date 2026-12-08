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
 * Tests for the Cypher 25 clauses {@code FILTER} and {@code LET}.
 *
 * @author Michael J. Simons
 */
class FilterAndLetIT {

	private static final Renderer RENDERER = Renderer
		.getRenderer(Configuration.newConfig().withDialect(Dialect.NEO4J_2026).build());

	private final Node person = Cypher.node("Person").named("p");

	private final Node movie = Cypher.node("Movie").named("m");

	@Test
	void clausesApiShouldWork() {

		var p = this.person;
		var statement = Statement.of(List.of(Clauses.match(false, List.of(p), null, null),
				Clauses.filter(p.property("born").gt(Cypher.literalOf(1960))),
				Clauses.let(List.of(p.property("name").as("name"))),
				Clauses.returning(false, List.of(Cypher.name("name")), null, null, null)));

		assertThat(RENDERER.render(statement))
			.isEqualTo("MATCH (p:`Person`) FILTER p.born > 1960 LET name = p.name RETURN name");
	}

	@Test
	void prettyPrintingShouldWork() {

		var renderer = Renderer
			.getRenderer(Configuration.newConfig().withDialect(Dialect.NEO4J_2026).withPrettyPrint(true).build());
		var p = this.person;
		var statement = Cypher.match(p)
			.filter(p.property("born").gt(Cypher.literalOf(1960)))
			.let(p.property("name").as("name"))
			.returning(Cypher.name("name"))
			.build();

		assertThat(renderer.render(statement)).isEqualTo("""
				MATCH (p:Person)
				FILTER p.born > 1960
				LET name = p.name
				RETURN name""");
	}

	@ParameterizedTest
	@EnumSource(Dialect.class)
	@SuppressWarnings({ "removal", "deprecation" })
	void dialectsMustSupportCypher25(Dialect dialect) {

		var p = this.person;
		var filter = Cypher.match(p).filter(p.property("born").gt(Cypher.literalOf(1960))).returning(p).build();
		var let = Cypher.match(p).let(p.property("name").as("name")).returning(Cypher.name("name")).build();
		var renderer = Renderer.getRenderer(Configuration.newConfig().withDialect(dialect).build());

		if (dialect == Dialect.NEO4J_5_DEFAULT_CYPHER || dialect == Dialect.NEO4J_5_CYPHER_25
				|| dialect == Dialect.NEO4J_2025 || dialect == Dialect.NEO4J_2026) {
			assertThat(renderer.render(filter)).endsWith("MATCH (p:`Person`) FILTER p.born > 1960 RETURN p");
			assertThat(renderer.render(let)).endsWith("MATCH (p:`Person`) LET name = p.name RETURN name");
		}
		else {
			assertThatIllegalArgumentException().isThrownBy(() -> renderer.render(filter))
				.withMessageStartingWith("FILTER is a Cypher 25 construct and cannot be rendered with dialect");
			assertThatIllegalArgumentException().isThrownBy(() -> renderer.render(let))
				.withMessageStartingWith("LET is a Cypher 25 construct and cannot be rendered with dialect");
		}
	}

	@Nested
	class Filter {

		@Test
		void afterMatch() {

			var statement = Cypher.match(FilterAndLetIT.this.person)
				.filter(FilterAndLetIT.this.person.property("born").gt(Cypher.literalOf(1960)))
				.returning(FilterAndLetIT.this.person)
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) FILTER p.born > 1960 RETURN p");
		}

		@Test
		void afterWhere() {

			var p = FilterAndLetIT.this.person;
			var statement = Cypher.match(p)
				.where(p.property("name").isNotNull())
				.filter(p.property("born").gt(Cypher.literalOf(1960)))
				.returning(p)
				.build();

			assertThat(RENDERER.render(statement))
				.isEqualTo("MATCH (p:`Person`) WHERE p.name IS NOT NULL FILTER p.born > 1960 RETURN p");
		}

		@Test
		void afterWith() {

			var p = FilterAndLetIT.this.person;
			var statement = Cypher.match(p)
				.with(p)
				.filter(p.property("born").gt(Cypher.literalOf(1960)))
				.returning(p)
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) WITH p FILTER p.born > 1960 RETURN p");
		}

		@Test
		void multipleFilters() {

			var p = FilterAndLetIT.this.person;
			var statement = Cypher.match(p)
				.filter(p.property("born").gt(Cypher.literalOf(1960)))
				.filter(p.property("born").lt(Cypher.literalOf(1970)))
				.returning(p)
				.build();

			assertThat(RENDERER.render(statement))
				.isEqualTo("MATCH (p:`Person`) FILTER p.born > 1960 FILTER p.born < 1970 RETURN p");
		}

		@Test
		void onPathPattern() {

			var p = FilterAndLetIT.this.person;
			var m = FilterAndLetIT.this.movie;
			var statement = Cypher.match(p, m).filter(p.relationshipTo(m, "ACTED_IN")).returning(p, m).build();

			assertThat(RENDERER.render(statement))
				.isEqualTo("MATCH (p:`Person`), (m:`Movie`) FILTER (p)-[:`ACTED_IN`]->(m) RETURN p, m");
		}

		@Test
		void asFirstPartOfTheNextQuery() {

			var p = FilterAndLetIT.this.person;
			var statement = Cypher.next(Cypher.match(p).returning(p).build(),
					Cypher.filter(p.property("born").gt(Cypher.literalOf(1960))).returning(p).build());

			assertThat(RENDERER.render(statement))
				.isEqualTo("MATCH (p:`Person`) RETURN p NEXT FILTER p.born > 1960 RETURN p");
		}

		@Test
		void conditionIsRequired() {

			var ongoingReading = Cypher.match(FilterAndLetIT.this.person);
			assertThatIllegalArgumentException().isThrownBy(() -> ongoingReading.filter((Condition) null))
				.withMessage("The condition to filter on is required.");
		}

		@Test
		void shouldBeInTheCatalog() {

			var p = FilterAndLetIT.this.person;
			var statement = Cypher.match(p).filter(p.property("born").gt(Cypher.literalOf(1960))).returning(p).build();

			assertThat(statement.getCatalog().getAllPropertyFilters().values()).singleElement()
				.satisfies(filters -> assertThat(filters).singleElement()
					.extracting(StatementCatalog.PropertyFilter::clause)
					.isEqualTo(StatementCatalog.Clause.FILTER));
		}

	}

	@Nested
	class Let {

		@Test
		void afterMatch() {

			var p = FilterAndLetIT.this.person;
			var statement = Cypher.match(p)
				.let(p.property("name").as("name"))
				.returning(p.getRequiredSymbolicName(), Cypher.name("name"))
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) LET name = p.name RETURN p, name");
		}

		@Test
		void multipleItems() {

			var statement = Cypher.let(Cypher.literalOf(1).as("a"), Cypher.literalOf(2).as("b"))
				.returning(Cypher.name("a"), Cypher.name("b"))
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("LET a = 1, b = 2 RETURN a, b");
		}

		@Test
		void boundExpressionsCanBeReused() {

			var p = FilterAndLetIT.this.person;
			var name = p.property("name").as("name");
			var statement = Cypher.match(p).let(name).returning(name).build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) LET name = p.name RETURN name");
		}

		@Test
		void boundVariablesCanBeUsedInLaterLets() {

			var a = Cypher.literalOf(1).as("a");
			var statement = Cypher.let(a)
				.let(Cypher.name("a").add(Cypher.literalOf(1)).as("b"))
				.returning(Cypher.name("b"))
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("LET a = 1 LET b = (a + 1) RETURN b");
		}

		@Test
		void afterWith() {

			var p = FilterAndLetIT.this.person;
			var statement = Cypher.match(p).with(p).let(p.property("name").as("n")).returning(Cypher.name("n")).build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) WITH p LET n = p.name RETURN n");
		}

		@Test
		void escaping() {

			var statement = Cypher.let(Cypher.literalOf(1).as("a b")).returning(Cypher.name("a b")).build();

			assertThat(RENDERER.render(statement)).isEqualTo("LET `a b` = 1 RETURN `a b`");
		}

		@Test
		void generatedNamesShouldBeConsistent() {

			var renderer = Renderer.getRenderer(
					Configuration.newConfig().withDialect(Dialect.NEO4J_2026).withGeneratedNames(true).build());
			var p = FilterAndLetIT.this.person;
			var statement = Cypher.match(p)
				.let(p.property("name").as("name"))
				.with(Cypher.name("name"))
				.returning(Cypher.name("name"))
				.build();

			assertThat(renderer.render(statement)).isEqualTo("MATCH (v0:`Person`) LET v1 = v0.name WITH v1 RETURN v1");

			// Same as with an alias defined by WITH
			var withAlias = Cypher.match(p)
				.with(p.property("name").as("name"))
				.with(Cypher.name("name"))
				.returning(Cypher.name("name"))
				.build();
			assertThat(renderer.render(withAlias))
				.isEqualTo("MATCH (v0:`Person`) WITH v0.name AS v1 WITH v1 RETURN v1");
		}

		@Test
		void itemsAreRequired() {

			assertThatIllegalArgumentException().isThrownBy(Cypher::let)
				.withMessage("At least one item to bind with LET is required.");
			assertThatIllegalArgumentException().isThrownBy(() -> Cypher.let((AliasedExpression) null))
				.withMessage("The items to bind with LET must not be null.");
		}

	}

	@Nested
	class AfterUpdates {

		private final Node p = FilterAndLetIT.this.person;

		@Test
		void afterCreate() {

			var statement = Cypher.create(this.p).filter(this.p.property("a").isNull()).returning(this.p).build();

			assertThat(RENDERER.render(statement)).isEqualTo("CREATE (p:`Person`) FILTER p.a IS NULL RETURN p");
		}

		@Test
		void afterMerge() {

			var statement = Cypher.merge(this.p).let("a", Cypher.literalOf(1)).returning(Cypher.name("a")).build();

			assertThat(RENDERER.render(statement)).isEqualTo("MERGE (p:`Person`) LET a = 1 RETURN a");
		}

		@Test
		void afterMergeAction() {

			var statement = Cypher.merge(this.p)
				.onCreate()
				.set(this.p.property("x").to(Cypher.literalOf(1)))
				.filter(this.p.property("y").isNull())
				.returning(this.p)
				.build();

			assertThat(RENDERER.render(statement))
				.isEqualTo("MERGE (p:`Person`) ON CREATE SET p.x = 1 FILTER p.y IS NULL RETURN p");
		}

		@Test
		void afterSet() {

			var statement = Cypher.match(this.p)
				.set(this.p.property("a").to(Cypher.literalOf(1)))
				.filter(this.p.property("b").isEqualTo(Cypher.literalOf(1)))
				.returning(this.p)
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) SET p.a = 1 FILTER p.b = 1 RETURN p");
		}

		@Test
		void afterRemove() {

			var statement = Cypher.match(this.p)
				.remove(this.p.property("a"))
				.let("b", this.p.property("b"))
				.returning(Cypher.name("b"))
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) REMOVE p.a LET b = p.b RETURN b");
		}

		@Test
		void afterDelete() {

			var statement = Cypher.match(this.p)
				.delete(this.p)
				.let("a", Cypher.literalOf(1))
				.returning(Cypher.name("a"))
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) DELETE p LET a = 1 RETURN a");
		}

		@Test
		void afterDetachDelete() {

			var statement = Cypher.match(this.p)
				.detachDelete(this.p)
				.filter(Cypher.literalTrue().asCondition())
				.returning(Cypher.literalOf(1).as("x"))
				.build();

			assertThat(RENDERER.render(statement))
				.isEqualTo("MATCH (p:`Person`) DETACH DELETE p FILTER true RETURN 1 AS x");
		}

	}

	@Nested
	class AfterYield {

		private final SymbolicName label = Cypher.name("label");

		@Test
		void afterStandaloneCall() {

			var statement = Cypher.call("db.labels")
				.yield(this.label)
				.filter(this.label.startsWith(Cypher.literalOf("A")))
				.returning(this.label)
				.build();

			assertThat(RENDERER.render(statement))
				.isEqualTo("CALL db.labels() YIELD label FILTER label STARTS WITH 'A' RETURN label");
		}

		@Test
		void afterStandaloneCallWithWhere() {

			var statement = Cypher.call("db.labels")
				.yield(this.label)
				.where(this.label.isNotEqualTo(Cypher.literalOf("B")))
				.filter(this.label.startsWith(Cypher.literalOf("A")))
				.returning(this.label)
				.build();

			assertThat(RENDERER.render(statement))
				.isEqualTo("CALL db.labels() YIELD label WHERE label <> 'B' FILTER label STARTS WITH 'A' RETURN label");
		}

		@Test
		void afterInQueryCall() {

			var p = FilterAndLetIT.this.person;
			var statement = Cypher.match(p)
				.call("db.labels")
				.yield(this.label)
				.let("x", this.label)
				.returning(p.getRequiredSymbolicName(), Cypher.name("x"))
				.build();

			assertThat(RENDERER.render(statement))
				.isEqualTo("MATCH (p:`Person`) CALL db.labels() YIELD label LET x = label RETURN p, x");
		}

	}

	@Nested
	class LetConveniences {

		@Test
		void withString() {

			var statement = Cypher.let("a", Cypher.literalOf(1))
				.let("b", Cypher.literalOf(2))
				.returning(Cypher.name("b"))
				.build();

			assertThat(RENDERER.render(statement)).isEqualTo("LET a = 1 LET b = 2 RETURN b");
		}

		@Test
		void withSymbolicName() {

			var p = FilterAndLetIT.this.person;
			var name = Cypher.name("name");
			var statement = Cypher.match(p).let(name, p.property("name")).returning(name).build();

			assertThat(RENDERER.render(statement)).isEqualTo("MATCH (p:`Person`) LET name = p.name RETURN name");
		}

		@Test
		void validation() {

			var value = Cypher.literalOf(1);
			var ongoingReading = Cypher.match(FilterAndLetIT.this.person);
			assertThatIllegalArgumentException().isThrownBy(() -> Cypher.let("", value))
				.withMessage("The variable to bind must not be null or empty.");
			assertThatIllegalArgumentException().isThrownBy(() -> Cypher.let("a", null))
				.withMessage("The value to bind must not be null.");
			assertThatIllegalArgumentException().isThrownBy(() -> ongoingReading.let((SymbolicName) null, value))
				.withMessage("The variable to bind must not be null.");
		}

	}

}
