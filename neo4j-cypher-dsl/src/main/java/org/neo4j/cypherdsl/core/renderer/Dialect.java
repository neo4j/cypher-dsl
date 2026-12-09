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
package org.neo4j.cypherdsl.core.renderer;

import java.util.Optional;
import java.util.function.Function;

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.Comparison;
import org.neo4j.cypherdsl.core.FunctionInvocation;
import org.neo4j.cypherdsl.core.Labels;
import org.neo4j.cypherdsl.core.PatternSelector;
import org.neo4j.cypherdsl.core.Subquery;
import org.neo4j.cypherdsl.core.With;
import org.neo4j.cypherdsl.core.ast.Visitable;
import org.neo4j.cypherdsl.core.ast.Visitor;

import static org.apiguardian.api.API.Status.STABLE;

/**
 * The dialect to be used when rendering a statement into Cypher.
 *
 * @author Michael J. Simons
 * @since 2022.3.0
 */
@API(status = STABLE, since = "2022.3.0")
public enum Dialect {

	/**
	 * Neo4j 4.4 and earlier.
	 */
	NEO4J_4 {
		private final DefaultNeo4j4HandlerSupplier handlerSupplier = new DefaultNeo4j4HandlerSupplier();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElseGet(() -> super.getHandler(visitable));
		}

		@Override
		boolean supportsVariableScopeClauses() {
			return false;
		}
	},

	/**
	 * Neo4j 5.
	 */
	NEO4J_5 {

		private final DefaultNeo4j5HandlerSupplier handlerSupplier = new DefaultNeo4j5HandlerSupplier();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElseGet(() -> super.getHandler(visitable));
		}

		@Override
		boolean supportsVariableScopeClauses() {
			return false;
		}
	},

	/**
	 * Enhanced Neo4j 5 dialect that renders importing with statements for call subqueries
	 * as variable scoped subqueries, suitable for Neo4j >= 5.23.
	 *
	 * @since 2024.1.0
	 */
	NEO4J_5_23 {
		private final DefaultNeo4j5HandlerSupplier handlerSupplier = new DefaultNeo4j5HandlerSupplierWithNewImportScopeSubquerySupport();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElseGet(() -> super.getHandler(visitable));
		}
	},

	/**
	 * A Neo4j 5.26 and higher dialect that always renders the {@code CYPHER 5} prefix.
	 * @since 2024.5.0
	 * @deprecated Use {@link #NEO4J_5_CYPHER_5} if necessary or
	 * {@link #NEO4J_5_DEFAULT_CYPHER} in all other cases.
	 */
	@SuppressWarnings("DeprecatedIsStillUsed")
	@Deprecated(forRemoval = true)
	NEO4J_5_26 {

		private final DefaultNeo4j5HandlerSupplier handlerSupplier = new DefaultNeo4j5HandlerSupplierWithDynamicLabelsSupport();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElseGet(() -> super.getHandler(visitable));
		}

		@Override
		Optional<String> getPrefix() {
			return Optional.of("CYPHER 5 ");
		}
	},

	/**
	 * Essentially the same as {@link #NEO4J_5_23} using the databases default Cypher
	 * version. This is the default dialect for Cypher-DSL 2025.0.0 and onwards.
	 *
	 * @since 2025.0.0
	 */
	NEO4J_5_DEFAULT_CYPHER {

		private final DefaultNeo4j5HandlerSupplier handlerSupplier = new DefaultNeo4j5HandlerSupplierWithDynamicLabelsSupport();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElseGet(() -> super.getHandler(visitable));
		}

		@Override
		boolean supportsCypher25() {
			return true;
		}
	},

	/**
	 * Essentially the same as {@link #NEO4J_5_23} but also enabling the {@code CYPHER 5}
	 * prefix on generated statements. This dialect works on Neo4j 5.26 and higher.
	 * Genrally, {@link #NEO4J_5_DEFAULT_CYPHER} is preferrable.
	 *
	 * @since 2025.0.0
	 */
	NEO4J_5_CYPHER_5 {

		private final DefaultNeo4j5HandlerSupplier handlerSupplier = new DefaultNeo4j5HandlerSupplierWithDynamicLabelsSupport();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElse(null);
		}

		@Override
		Optional<String> getPrefix() {
			return Optional.of("CYPHER 5 ");
		}
	},

	/**
	 * Essentially the same as {@link #NEO4J_5_23} but also enabling the {@code CYPHER 25}
	 * prefix on generated statements. This dialect works on Neo4j 5.26 and higher.
	 * Genrally, {@link #NEO4J_5_23} is preferable.
	 *
	 * @since 2025.0.0
	 */
	NEO4J_5_CYPHER_25 {

		private final DefaultNeo4j5HandlerSupplier handlerSupplier = new DefaultNeo4j5HandlerSupplierWithDynamicLabelsSupport();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElse(null);
		}

		@Override
		Optional<String> getPrefix() {
			return Optional.of("CYPHER 25 ");
		}

		@Override
		boolean supportsCypher25() {
			return true;
		}
	},

	/**
	 * A placeholder for Neo4j 2025 calver. Same behaviour as
	 * {@link #NEO4J_5_DEFAULT_CYPHER} in this version of Cypher-DSL.
	 *
	 * @since 2025.0.0
	 * @deprecated Use {@link #NEO4J_2026} for Neo4j 2026 and later using Cypher 25 or
	 * {@link #NEO4J_5_DEFAULT_CYPHER} when the default Cypher version of the database
	 * shall be used.
	 */
	@SuppressWarnings("DeprecatedIsStillUsed")
	@Deprecated(since = "2026.0.0", forRemoval = true)
	NEO4J_2025 {

		private final DefaultNeo4j5HandlerSupplier handlerSupplier = new DefaultNeo4j5HandlerSupplierWithDynamicLabelsSupport();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElse(null);
		}

		@Override
		boolean supportsCypher25() {
			return true;
		}
	},

	/**
	 * A dialect for Neo4j 2026 calver. It does not render a {@code CYPHER} prefix, but
	 * assumes Cypher 25 being the default Cypher version of the database. Hence, it
	 * renders constructs that only exist in Cypher 25, such as {@code NEXT}.
	 *
	 * @since 2026.0.0
	 */
	NEO4J_2026 {

		private final DefaultNeo4j5HandlerSupplier handlerSupplier = new DefaultNeo4j5HandlerSupplierWithDynamicLabelsSupport();

		@Override
		Class<? extends Visitor> getHandler(Visitable visitable) {
			return this.handlerSupplier.apply(visitable).orElse(null);
		}

		@Override
		boolean supportsCypher25() {
			return true;
		}
	};

	Class<? extends Visitor> getHandler(Visitable visitable) {
		return null;
	}

	/**
	 * {@return true if this dialect is able to render Cypher 25 constructs}
	 */
	boolean supportsCypher25() {
		return false;
	}

	/**
	 * Variable scope clauses for subqueries ({@code CALL (a, b) {}}) have been introduced
	 * with Neo4j 5.23.
	 * @return {@literal true} if this dialect is able to render variable scope clauses
	 */
	boolean supportsVariableScopeClauses() {
		return true;
	}

	Optional<String> getPrefix() {
		return Optional.empty();
	}

	private static final class DefaultNeo4j4HandlerSupplier
			implements Function<Visitable, Optional<Class<? extends Visitor>>> {

		@Override
		public Optional<Class<? extends Visitor>> apply(Visitable visitable) {
			if (visitable instanceof PatternSelector) {
				return Optional.of(PatternSelectorVisitorPreNeo4j521.class);
			}
			else if (visitable instanceof Labels) {
				return Optional.of(Neo4j5Pre26LabelsVisitor.class);
			}
			return Optional.empty();
		}

	}

	private static class DefaultNeo4j5HandlerSupplier
			implements Function<Visitable, Optional<Class<? extends Visitor>>> {

		@Override
		public Optional<Class<? extends Visitor>> apply(Visitable visitable) {
			if (visitable instanceof FunctionInvocation) {
				return Optional.of(Neo4j5FunctionInvocationVisitor.class);
			}
			else if (visitable instanceof Comparison) {
				return Optional.of(Neo4j5ComparisonVisitor.class);
			}
			else if (visitable instanceof PatternSelector) {
				return Optional.of(PatternSelectorVisitorPreNeo4j521.class);
			}
			else if (visitable instanceof Labels) {
				return Optional.of(Neo4j5Pre26LabelsVisitor.class);
			}
			return Optional.empty();
		}

	}

	private static class DefaultNeo4j5HandlerSupplierWithNewImportScopeSubquerySupport
			extends DefaultNeo4j5HandlerSupplier {

		@Override
		public Optional<Class<? extends Visitor>> apply(Visitable visitable) {
			if (visitable instanceof PatternSelector) {
				return Optional.empty();
			}
			return super.apply(visitable).or(() -> {
				if (visitable instanceof Subquery || visitable instanceof With) {
					return Optional.of(Neo4j523SubqueryVisitor.class);
				}
				return Optional.empty();
			});
		}

	}

	private static final class DefaultNeo4j5HandlerSupplierWithDynamicLabelsSupport
			extends DefaultNeo4j5HandlerSupplierWithNewImportScopeSubquerySupport {

		@Override
		public Optional<Class<? extends Visitor>> apply(Visitable visitable) {
			if (visitable instanceof Labels) {
				return Optional.empty();
			}
			return super.apply(visitable);
		}

	}

}
