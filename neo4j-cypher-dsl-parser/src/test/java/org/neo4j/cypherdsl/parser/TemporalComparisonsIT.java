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

import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestInstance;
import org.junit.jupiter.api.TestInstance.Lifecycle;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.neo4j.cypherdsl.core.Cypher;
import org.neo4j.cypherdsl.core.renderer.Configuration;
import org.neo4j.cypherdsl.core.renderer.Dialect;
import org.neo4j.cypherdsl.core.renderer.Renderer;
import org.neo4j.driver.AuthTokens;
import org.neo4j.driver.Driver;
import org.neo4j.driver.GraphDatabase;
import org.testcontainers.junit.jupiter.Testcontainers;
import org.testcontainers.neo4j.Neo4jContainer;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * Verifies that the temporal comparison operators are parsed, rendered and executed
 * correctly by the database.
 *
 * @author Michael J. Simons
 */
@TestInstance(Lifecycle.PER_CLASS)
@Testcontainers(disabledWithoutDocker = true)
class TemporalComparisonsIT {

	private static final Renderer RENDERER = Renderer
		.getRenderer(Configuration.newConfig().withDialect(Dialect.NEO4J_2026).alwaysEscapeNames(false).build());

	@SuppressWarnings("resource") // On purpose to reuse this
	private final Neo4jContainer neo4j = new Neo4jContainer("neo4j:%s".formatted(System.getProperty("neo4j.version")))
		.withEnv("NEO4J_db_query_default__language", "CYPHER_25")
		.withReuse(true);

	private Driver driver;

	@BeforeAll
	void startNeo4j() {
		this.neo4j.start();
		this.driver = GraphDatabase.driver(this.neo4j.getBoltUrl(),
				AuthTokens.basic("neo4j", this.neo4j.getAdminPassword()));
		try (var session = this.driver.session()) {
			session.run("MATCH (n) DETACH DELETE n").consume();
			session.run("""
					CREATE
					(:Event {name: 'utc', at: datetime('2026-10-01T10:00:00Z')}),
					(:Event {name: 'cet', at: datetime('2026-10-01T12:00:00+02:00')}),
					(:Event {name: 'earlier', at: datetime('2026-10-01T09:00:00Z')}),
					(:Event {name: 'later', at: datetime('2026-10-01T11:00:00Z')})
					""").consume();
		}
	}

	@AfterAll
	void shutdownDriver() {
		this.driver.close();
	}

	@ParameterizedTest
	@CsvSource(delimiterString = "=>", textBlock = """
			IS BEFORE                => earlier
			IS AFTER                 => later
			IS SAME INSTANT          => cet,utc
			IS SAME REPRESENTATION   => utc
			IS NOT BEFORE            => cet,later,utc
			IS NOT SAME INSTANT      => earlier,later
			IS NOT SAME REPRESENTATION => cet,earlier,later
			""")
	void parsedStatementsShouldBeExecutable(String operator, String expected) {

		var cypher = RENDERER.render(CypherParser.parse("""
				MATCH (e:Event) WHERE e.at %s datetime('2026-10-01T10:00:00Z')
				RETURN e.name AS name ORDER BY name
				""".formatted(operator)));

		assertThat(execute(cypher)).containsExactly(expected.split(","));
	}

	@Test
	void builtStatementsShouldBeExecutable() {

		var e = Cypher.node("Event").named("e");
		var at = e.property("at");
		var statement = Cypher.match(e)
			.where(at.isAfter(Cypher.datetime("2026-10-01T09:00:00Z"))
				.and(at.isBefore(Cypher.datetime("2026-10-01T11:00:00Z"))))
			.returning(e.property("name").as("name"))
			.orderBy(Cypher.name("name"))
			.build();

		assertThat(execute(RENDERER.render(statement))).containsExactly("cet", "utc");
	}

	private List<String> execute(String cypher) {

		try (var session = this.driver.session()) {
			return session.run(cypher).list(r -> r.get("name").asString());
		}
	}

}
