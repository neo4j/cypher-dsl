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

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.annotations.CheckReturnValue;
import org.neo4j.cypherdsl.core.internal.RelationshipPatternCondition;
import org.neo4j.cypherdsl.core.utils.Assertions;

import static org.apiguardian.api.API.Status.STABLE;

/**
 * A step exposing a {@link #filter(Condition)} method. {@code FILTER} is a Cypher 25
 * construct, dialects not supporting Cypher 25 will refuse to render it.
 *
 * @author Michael J. Simons
 * @since 2026.0.0
 */
@API(status = STABLE, since = "2026.0.0")
public interface ExposesFilter {

	/**
	 * Adds a {@code FILTER} clause, filtering the rows of the query so far.
	 * @param condition the condition to filter on, must not be {@literal null}
	 * @return an ongoing reading query
	 */
	@CheckReturnValue
	StatementBuilder.OngoingReading filter(Condition condition);

	/**
	 * Adds a {@code FILTER} clause based on a path pattern.
	 * @param pathPattern the path pattern to filter on, must not be {@literal null}
	 * @return an ongoing reading query
	 */
	@CheckReturnValue
	default StatementBuilder.OngoingReading filter(RelationshipPattern pathPattern) {

		Assertions.notNull(pathPattern, "The path pattern must not be null.");
		return this.filter(RelationshipPatternCondition.of(pathPattern));
	}

}
