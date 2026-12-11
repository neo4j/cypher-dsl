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

import java.util.Collection;

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.annotations.CheckReturnValue;
import org.neo4j.cypherdsl.core.utils.Assertions;

import static org.apiguardian.api.API.Status.STABLE;

/**
 * A step exposing a {@link #let(AliasedExpression...)} method. {@code LET} is a Cypher 25
 * construct, dialects not supporting Cypher 25 will refuse to render it.
 *
 * @author Michael J. Simons
 * @since 2026.0.0
 */
@API(status = STABLE, since = "2026.0.0")
public interface ExposesLet {

	/**
	 * Adds a {@code LET} clause, binding each expression to its alias, for example
	 * {@code let(n.property("name").as("name"))} renders as {@code LET name = n.name}.
	 * All variables already in scope stay in scope.
	 * @param items the expressions to bind, must not be empty
	 * @return an ongoing reading query
	 */
	@CheckReturnValue
	StatementBuilder.OngoingReading let(AliasedExpression... items);

	/**
	 * Adds a {@code LET} clause, binding a single value to a variable, for example
	 * {@code let("name", n.property("name"))} renders as {@code LET name = n.name}.
	 * @param variable the name of the variable to bind
	 * @param value the value to bind
	 * @return an ongoing reading query
	 */
	@CheckReturnValue
	default StatementBuilder.OngoingReading let(String variable, Expression value) {

		Assertions.hasText(variable, "The variable to bind must not be null or empty.");
		Assertions.notNull(value, "The value to bind must not be null.");
		return let(value.as(variable));
	}

	/**
	 * Adds a {@code LET} clause, binding a single value to a variable, for example
	 * {@code let(Cypher.name("name"), n.property("name"))} renders as
	 * {@code LET name = n.name}.
	 * @param variable the variable to bind
	 * @param value the value to bind
	 * @return an ongoing reading query
	 */
	@CheckReturnValue
	default StatementBuilder.OngoingReading let(SymbolicName variable, Expression value) {

		Assertions.notNull(variable, "The variable to bind must not be null.");
		Assertions.notNull(value, "The value to bind must not be null.");
		return let(value.as(variable));
	}

	/**
	 * Adds a {@code LET} clause, binding each expression to its alias.
	 * @param items the expressions to bind, must not be empty
	 * @return an ongoing reading query
	 * @see #let(AliasedExpression...)
	 */
	@CheckReturnValue
	default StatementBuilder.OngoingReading let(Collection<AliasedExpression> items) {

		Assertions.notNull(items, "At least one item to bind with LET is required.");
		return let(items.toArray(AliasedExpression[]::new));
	}

}
