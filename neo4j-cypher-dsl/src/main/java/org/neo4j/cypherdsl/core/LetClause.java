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
import java.util.Objects;

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.ast.TypedSubtree;
import org.neo4j.cypherdsl.core.ast.Visitor;
import org.neo4j.cypherdsl.core.utils.Assertions;

import static org.apiguardian.api.API.Status.STABLE;

/**
 * The {@code LET} clause, binding the values of expressions to new variables while
 * keeping all variables already in scope. It is the same as
 * {@code WITH *, expression AS variable}, but can be used without breaking the query into
 * several parts. This is a Cypher 25 construct, dialects not supporting Cypher 25 will
 * refuse to render it.
 *
 * @author Michael J. Simons
 * @since 2026.0.0
 */
@API(status = STABLE, since = "2026.0.0")
public final class LetClause extends AbstractClause implements Clause {

	private final LetItems items;

	LetClause(List<AliasedExpression> items) {
		Assertions.isTrue(items != null && !items.isEmpty(), "At least one item to bind with LET is required.");
		Assertions.isTrue(items.stream().allMatch(Objects::nonNull), "The items to bind with LET must not be null.");
		this.items = new LetItems(items.stream().map(LetItem::new).toList());
	}

	@Override
	public void accept(Visitor visitor) {
		visitor.enter(this);
		this.items.accept(visitor);
		visitor.leave(this);
	}

	private static final class LetItems extends TypedSubtree<LetItem> {

		LetItems(List<LetItem> children) {
			super(children);
		}

	}

}
