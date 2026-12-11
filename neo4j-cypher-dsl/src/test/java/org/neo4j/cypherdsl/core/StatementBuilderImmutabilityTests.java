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

import org.junit.jupiter.api.Nested;
import org.junit.jupiter.api.Test;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * Making sure that each step of the statement builder can be reused without affecting
 * statements derived from it.
 *
 * @author Michael J. Simons
 */
class StatementBuilderImmutabilityTests {

	private final Node node = Cypher.anyNode().named("foo");

	@Test
	void ongoingReadingShouldBeImmutable() {

		var match = Cypher.match(this.node);

		var otherStatement = match.with(this.node).returning(this.node.property("foo")).build();
		var cypher = match.returning(Cypher.asterisk()).build().getCypher();

		assertThat(cypher).isEqualTo("MATCH (foo) RETURN *");
		assertThat(otherStatement.getCypher()).isEqualTo("MATCH (foo) WITH foo RETURN foo.foo");
	}

	@Test
	void conditionsShouldNotLeak() {

		var match = Cypher.match(this.node);
		var withWhere = match.where(this.node.property("a").isTrue());
		var withAnd = withWhere.and(this.node.property("b").isTrue());

		assertThat(match.returning(this.node).build().getCypher()).isEqualTo("MATCH (foo) RETURN foo");
		assertThat(withWhere.returning(this.node).build().getCypher())
			.isEqualTo("MATCH (foo) WHERE foo.a = true RETURN foo");
		assertThat(withAnd.returning(this.node).build().getCypher())
			.isEqualTo("MATCH (foo) WHERE (foo.a = true AND foo.b = true) RETURN foo");
	}

	@Test
	void hintsShouldNotLeak() {

		var match = Cypher.match(this.node);
		var withHint = match.usingJoinOn(this.node.getRequiredSymbolicName());

		assertThat(match.returning(this.node).build().getCypher()).isEqualTo("MATCH (foo) RETURN foo");
		assertThat(withHint.returning(this.node).build().getCypher())
			.isEqualTo("MATCH (foo) USING JOIN ON foo RETURN foo");
	}

	@Test
	void withShouldBeImmutable() {

		var with = Cypher.match(this.node).with(this.node);
		var withWhere = with.where(this.node.property("a").isTrue());
		var withOrder = with.orderBy(this.node.property("a")).descending().limit(1);

		assertThat(with.returning(this.node).build().getCypher()).isEqualTo("MATCH (foo) WITH foo RETURN foo");
		assertThat(withWhere.returning(this.node).build().getCypher())
			.isEqualTo("MATCH (foo) WITH foo WHERE foo.a = true RETURN foo");
		assertThat(withOrder.returning(this.node).build().getCypher())
			.isEqualTo("MATCH (foo) WITH foo ORDER BY foo.a DESC LIMIT 1 RETURN foo");
		// Building twice from the same step must not lose anything
		assertThat(with.returning(this.node).build().getCypher()).isEqualTo("MATCH (foo) WITH foo RETURN foo");
	}

	@Test
	void returnShouldBeImmutable() {

		var returning = Cypher.match(this.node).returning(this.node);
		var ordered = returning.orderBy(this.node.property("a").descending());
		var limited = ordered.limit(10);

		assertThat(returning.build().getCypher()).isEqualTo("MATCH (foo) RETURN foo");
		assertThat(ordered.build().getCypher()).isEqualTo("MATCH (foo) RETURN foo ORDER BY foo.a DESC");
		assertThat(limited.build().getCypher()).isEqualTo("MATCH (foo) RETURN foo ORDER BY foo.a DESC LIMIT 10");
		// Building twice from the same step must not lose the order
		assertThat(ordered.build().getCypher()).isEqualTo("MATCH (foo) RETURN foo ORDER BY foo.a DESC");
	}

	@Test
	void updatesShouldBeImmutable() {

		var merge = Cypher.merge(this.node);
		var onCreate = merge.onCreate().set(this.node.property("created").to(Cypher.literalTrue()));
		var onMatch = onCreate.onMatch().set(this.node.property("matched").to(Cypher.literalTrue()));
		var set = merge.set(this.node.property("x").to(Cypher.literalOf(1)));

		assertThat(merge.build().getCypher()).isEqualTo("MERGE (foo)");
		assertThat(onCreate.build().getCypher()).isEqualTo("MERGE (foo) ON CREATE SET foo.created = true");
		assertThat(onMatch.build().getCypher())
			.isEqualTo("MERGE (foo) ON CREATE SET foo.created = true ON MATCH SET foo.matched = true");
		assertThat(set.build().getCypher()).isEqualTo("MERGE (foo) SET foo.x = 1");
		assertThat(set.returning(this.node).build().getCypher()).isEqualTo("MERGE (foo) SET foo.x = 1 RETURN foo");
		assertThat(merge.build().getCypher()).isEqualTo("MERGE (foo)");
	}

	@Test
	void callsShouldBeImmutable() {

		var call = Cypher.match(this.node).call("db.labels");
		var yielding = call.yield("label");

		assertThat(call.withoutResults().returning(this.node).build().getCypher())
			.isEqualTo("MATCH (foo) CALL db.labels() RETURN foo");
		assertThat(yielding.returning("label").build().getCypher())
			.isEqualTo("MATCH (foo) CALL db.labels() YIELD label RETURN label");

		var standalone = Cypher.call("db.labels");
		var withArgs = standalone.withArgs(Cypher.literalOf(1));
		assertThat(standalone.build().getCypher()).isEqualTo("CALL db.labels()");
		assertThat(withArgs.build().getCypher()).isEqualTo("CALL db.labels(1)");
	}

	@Test
	void unwindAndForeachShouldBeImmutable() {

		var match = Cypher.match(this.node);
		var unwound = match.unwind(Cypher.listOf(Cypher.literalOf(1))).as("x");
		var foreach = match.foreach(Cypher.name("x"))
			.in(Cypher.listOf(Cypher.literalOf(1)))
			.apply((UpdatingClause) Clauses.create(java.util.List.of(Cypher.node("N"))));

		assertThat(match.returning(this.node).build().getCypher()).isEqualTo("MATCH (foo) RETURN foo");
		assertThat(unwound.returning(this.node).build().getCypher())
			.isEqualTo("MATCH (foo) UNWIND [1] AS x RETURN foo");
		assertThat(foreach.build().getCypher()).isEqualTo("MATCH (foo) FOREACH (x IN [1] | CREATE (:`N`))");
	}

	@Test
	void loadCSVShouldBeImmutable() {

		var loadCSV = Cypher.match(this.node).with(this.node).loadCSV(URI.create("file:///a.csv"));
		var a = loadCSV.as("a");
		var b = loadCSV.as("b");

		assertThat(a.returning(Cypher.name("a")).build().getCypher())
			.isEqualTo("MATCH (foo) WITH foo LOAD CSV FROM 'file:///a.csv' AS a RETURN a");
		assertThat(b.returning(Cypher.name("b")).build().getCypher())
			.isEqualTo("MATCH (foo) WITH foo LOAD CSV FROM 'file:///a.csv' AS b RETURN b");
	}

	@Test
	void patternComprehensionsShouldBeImmutable() {

		var definition = Cypher.listBasedOn(this.node.relationshipTo(Cypher.anyNode().named("b")))
			.where(this.node.property("a").isTrue());
		var withAnd = definition.and(this.node.property("b").isTrue());

		var cypher = Cypher.returning(definition.returning(this.node)).build().getCypher();
		assertThat(cypher).isEqualTo("RETURN [(foo)-->(b) WHERE foo.a = true | foo]");
		cypher = Cypher.returning(withAnd.returning(this.node)).build().getCypher();
		assertThat(cypher).isEqualTo("RETURN [(foo)-->(b) WHERE (foo.a = true AND foo.b = true) | foo]");
	}

	/**
	 * Steps that used to return a builder that dropped the preceding step.
	 */
	@Nested
	class StepsMustNotBeDropped {

		private final Node node = Cypher.anyNode().named("foo");

		@Test
		void finishAfterWith() {

			var cypher = Cypher.match(this.node).with(this.node).finish().build().getCypher();
			assertThat(cypher).isEqualTo("MATCH (foo) WITH foo FINISH");
		}

		@Test
		void finishAfterInQueryCall() {

			var cypher = Cypher.match(this.node).call("db.labels").yield("label").finish().build().getCypher();
			assertThat(cypher).isEqualTo("MATCH (foo) CALL db.labels() YIELD label FINISH");
		}

		@Test
		void finishAfterStandaloneCall() {

			var cypher = Cypher.call("db.labels").yield("label").finish().build().getCypher();
			assertThat(cypher).isEqualTo("CALL db.labels() YIELD label FINISH");
		}

		@Test
		void fieldTerminatorAfterWith() {

			var cypher = Cypher.match(this.node)
				.with(this.node)
				.loadCSV(URI.create("file:///a.csv"))
				.as("row")
				.withFieldTerminator(";")
				.returning(Cypher.name("row"))
				.build()
				.getCypher();
			assertThat(cypher)
				.isEqualTo("MATCH (foo) WITH foo LOAD CSV FROM 'file:///a.csv' AS row FIELDTERMINATOR ';' RETURN row");
		}

	}

}
