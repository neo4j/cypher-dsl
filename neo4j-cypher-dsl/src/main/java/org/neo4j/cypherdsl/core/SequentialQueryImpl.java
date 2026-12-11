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

import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.ast.Visitable;
import org.neo4j.cypherdsl.core.ast.Visitor;
import org.neo4j.cypherdsl.core.utils.Assertions;

import static org.apiguardian.api.API.Status.INTERNAL;

/**
 * Two or more queries combined with {@code NEXT}. The variables returned by one query are
 * in scope of the following query.
 *
 * @author Michael J. Simons
 * @since 2026.0.0
 */
@API(status = INTERNAL, since = "2026.0.0")
final class SequentialQueryImpl extends AbstractStatement implements Statement.SequentialQuery {

	private final Statement firstQuery;

	private final List<NextClause> parts;

	private SequentialQueryImpl(Statement firstQuery, List<NextClause> nextClauses) {
		this.firstQuery = firstQuery;
		this.parts = nextClauses;
	}

	/**
	 * Creates a new sequential query. Sequential queries passed as parts are flattened,
	 * as {@code (a NEXT b) NEXT c} is the same as {@code a NEXT b NEXT c}.
	 * @param queries the queries to combine
	 * @return a new sequential query
	 */
	static SequentialQueryImpl create(List<Statement> queries) {

		Assertions.isTrue(queries != null && queries.size() >= 2, "At least two queries are needed.");

		var parts = new ArrayList<Statement>();
		for (var query : queries) {
			Assertions.notNull(query, "Queries to be combined with NEXT must not be null.");
			if (query instanceof SequentialQueryImpl sequentialQuery) {
				parts.add(sequentialQuery.firstQuery);
				sequentialQuery.accept(new Visitor() {
					private final AtomicBoolean collect = new AtomicBoolean(false);

					@Override
					public void enter(Visitable segment) {
						if (segment instanceof NextClause) {
							this.collect.set(true);
						}
						else if (segment instanceof Statement statement && this.collect.compareAndSet(true, false)) {
							parts.add(statement);
						}
					}
				});
			}
			else {
				Assertions.isTrue(!(query instanceof DecoratedQuery),
						"Decorated queries (EXPLAIN, PROFILE or USE) cannot be combined with NEXT, decorate the combined query instead.");
				parts.add(query);
			}
		}

		for (int i = 0; i < parts.size() - 1; ++i) {
			Assertions.isTrue(parts.get(i).doesReturnOrYield(),
					"All queries but the last one combined with NEXT must return something.");
		}

		return new SequentialQueryImpl(parts.get(0), parts.stream().skip(1).map(NextClause::new).toList());
	}

	@Override
	public boolean doesReturnOrYield() {
		return this.parts.get(this.parts.size() - 1).doesReturnOrYield();
	}

	@Override
	public void accept(Visitor visitor) {
		visitor.enter(this);
		this.firstQuery.accept(visitor);
		this.parts.forEach(nextClause -> nextClause.accept(visitor));
		visitor.leave(this);
	}

}
