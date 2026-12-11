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

import java.util.Optional;

import org.apiguardian.api.API;

import static org.apiguardian.api.API.Status.STABLE;

/**
 * A thing that can be identified by a {@link SymbolicName symbolic name}. Despite the
 * name of this interface, implementing it does not mean an instance actually has a name:
 * {@link #getSymbolicName()} returns an {@link Optional} that is empty for anonymous
 * elements.
 * <p>
 * The most prominent implementations are {@link Node nodes} and {@link Relationship
 * relationships} (via {@link PropertyContainer}), which are not named by default: a node
 * created through {@link Cypher#node(String, String...)} stays anonymous until it is
 * given a name with {@link Node#named(String)}. A {@link NamedPath}, on the other hand,
 * always has a name.
 * <p>
 * Operations that need to refer to the element, such as {@link #asExpression()} or
 * {@link #getRequiredSymbolicName()}, throw an {@link IllegalStateException} when used on
 * an element without a name.
 *
 * @author Michael J. Simons
 * @since 1.0
 */
@API(status = STABLE, since = "1.0")
public non-sealed interface Named extends IdentifiableElement {

	/**
	 * {@return an optional symbolic name}
	 */
	Optional<SymbolicName> getSymbolicName();

	/**
	 * Return a symbolic name.
	 * @return a symbolic name
	 * @throws IllegalStateException if this has not been named yet.
	 */
	default SymbolicName getRequiredSymbolicName() {
		return getSymbolicName().orElseThrow(() -> new IllegalStateException("No name present."));
	}

	@Override
	default Expression asExpression() {
		return getRequiredSymbolicName();
	}

}
