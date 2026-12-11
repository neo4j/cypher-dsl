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
import java.util.Map;

import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.TestInstance;
import org.junit.jupiter.api.TestInstance.Lifecycle;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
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
 * Verifies that extended simple case expressions keep their semantics when being parsed
 * and rendered again.
 *
 * @author Michael J. Simons
 */
@TestInstance(Lifecycle.PER_CLASS)
@Testcontainers(disabledWithoutDocker = true)
class ExtendedCaseIT {

	private static final Renderer RENDERER = Renderer
		.getRenderer(Configuration.newConfig().withDialect(Dialect.NEO4J_2026).build());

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
	}

	@AfterAll
	void shutdownDriver() {
		this.driver.close();
	}

	@ParameterizedTest
	@ValueSource(strings = {
			"UNWIND [null, -1, 0, 1, 5, 10, 20] AS v RETURN CASE v WHEN IS NULL THEN 'null' WHEN < 0 THEN 'negative' WHEN 0, 1 THEN 'small' WHEN <= 10 THEN 'medium' ELSE 'large' END AS r",
			"UNWIND [null, 1, 2, 3] AS v RETURN CASE v WHEN > 1 THEN 'a' WHEN IS NOT NULL THEN 'b' ELSE 'c' END AS r",
			"UNWIND [null, 1, 2, 3] AS v RETURN CASE v WHEN <> 2 THEN 'a' WHEN = 2 THEN 'b' ELSE 'c' END AS r",
			"UNWIND [null, 1, 2, 3] AS v RETURN CASE v WHEN IN [1, 3] THEN 'a' ELSE 'b' END AS r",
			"UNWIND [false, true] AS v RETURN CASE v WHEN v = true THEN 'a' ELSE 'b' END AS r",
			"UNWIND ['apple', 'banana', 'cherry', null] AS v RETURN CASE v WHEN STARTS WITH 'a' THEN 1 WHEN ENDS WITH 'y' THEN 2 WHEN CONTAINS 'nan' THEN 3 WHEN =~ 'x.*' THEN 4 ELSE 5 END AS r",
			"UNWIND [datetime('2026-10-01T09:00:00Z'), datetime('2026-10-01T12:00:00+02:00'), datetime('2026-10-01T10:00:00Z'), datetime('2026-10-01T11:00:00Z')] AS v RETURN CASE v WHEN IS BEFORE datetime('2026-10-01T10:00:00Z') THEN 'before' WHEN IS SAME REPRESENTATION datetime('2026-10-01T10:00:00Z') THEN 'same' WHEN IS SAME INSTANT datetime('2026-10-01T10:00:00Z') THEN 'instant' WHEN IS AFTER datetime('2026-10-01T10:00:00Z') THEN 'after' END AS r" })
	void shouldKeepSemantics(String query) {

		var translated = RENDERER.render(CypherParser.parse(query));

		var expected = execute(query);
		assertThat(expected).isNotEmpty();
		assertThat(execute(translated)).isEqualTo(expected);
	}

	private List<Map<String, Object>> execute(String cypher) {

		try (var session = this.driver.session()) {
			return session.run(cypher).list(r -> r.asMap());
		}
	}

}
