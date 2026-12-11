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

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.ast.Visitor;

import static org.apiguardian.api.API.Status.INTERNAL;
import static org.apiguardian.api.API.Status.STABLE;

/**
 * Represents a "callable" sub-query. A sub-query can contain statement that returns
 * something (standard statements, union statements and calls to stored procedures,
 * yielding their elements). Sub-queries can be nested.
 *
 * @author Michael J. Simons
 * @since 2020.1.2
 */
@API(status = STABLE, since = "2020.1.2")
@Neo4jVersion(minimum = "4.0.0")
public final class Subquery extends AbstractClause implements Clause {

	private final ImportingWith importingWith;

	private final ImportScope importScope;

	private final Statement statement;

	private final RawLiteral rawStatement;

	private Subquery(ImportingWith importingWith, ImportScope importScope, Statement statement) {
		this.importingWith = importingWith;
		this.importScope = importScope;
		this.statement = statement;
		this.rawStatement = null;
	}

	private Subquery(RawLiteral rawStatement) {
		this.rawStatement = rawStatement;
		this.importingWith = null;
		this.importScope = ImportScope.INFERRED;
		this.statement = null;
	}

	static Subquery raw(String format, Object... mixedArgs) {
		return new Subquery(RawLiteral.create(format, mixedArgs));
	}

	/**
	 * The {@code statement} can either be a unit sub-query, used to modify the graph.
	 * Those won't impact the amount of rows returned by the enclosing query. In case it's
	 * a statement that returns or yields values it must ensure that it does not return
	 * variables with the same names as variables in the enclosing query.
	 * @param statement the statement to wrap into a sub-query.
	 * @param imports the variables imported into the subquery
	 * @return a sub-query.
	 */
	static Subquery call(Statement statement, IdentifiableElement... imports) {
		return new Subquery(ImportingWith.of(imports), ImportScope.INFERRED, statement);
	}

	/**
	 * Creates a subquery with an explicit variable scope, importing exactly the given
	 * variables. An empty list of imports creates a subquery importing nothing at all
	 * ({@code CALL () {}}).
	 * @param statement the statement to wrap into a sub-query
	 * @param imports the variables imported into the subquery
	 * @return a sub-query
	 */
	static Subquery callImporting(Statement statement, List<? extends IdentifiableElement> imports) {
		return new Subquery(ImportingWith.of(imports.toArray(IdentifiableElement[]::new)), ImportScope.EXPLICIT,
				statement);
	}

	/**
	 * Creates a subquery importing all variables of the enclosing query ({@code CALL (*)
	 * {}}).
	 * @param statement the statement to wrap into a sub-query
	 * @return a sub-query
	 */
	static Subquery callImportingAll(Statement statement) {
		return new Subquery(new ImportingWith(), ImportScope.ALL, statement);
	}

	@Override
	public void accept(Visitor visitor) {

		visitor.enter(this);
		if (this.rawStatement != null) {
			this.rawStatement.accept(visitor);
		}
		else {
			this.importingWith.accept(visitor);
			this.statement.accept(visitor);
		}
		visitor.leave(this);
	}

	@API(status = INTERNAL)
	InTransactions inTransactionsOf(Integer rows) {
		return new InTransactions(this, rows);
	}

	/**
	 * {@return <code>true</code> if this sub-query yields any items}
	 */
	@API(status = INTERNAL)
	public boolean doesReturnOrYield() {
		return this.statement != null && this.statement.doesReturnOrYield();
	}

	/**
	 * {@return the importing with clause if any}
	 */
	@API(status = INTERNAL)
	public With importingWith() {
		var imports = (this.importingWith != null) ? this.importingWith.imports() : null;
		if (imports == null && this.importScope == ImportScope.INFERRED
				&& this.statement instanceof ClausesBasedStatement cbs) {
			return cbs.getClauses()
				.stream()
				.findFirst()
				.filter(With.class::isInstance)
				.map(With.class::cast)
				.orElse(null);
		}
		return imports;
	}

	/**
	 * {@return true if this subquery imports all variables of the enclosing query}
	 */
	@API(status = INTERNAL)
	public boolean importsAll() {
		return this.importScope == ImportScope.ALL;
	}

	/**
	 * {@return true if this subquery has an explicit variable scope}
	 */
	@API(status = INTERNAL)
	public boolean hasExplicitImportScope() {
		return this.importScope != ImportScope.INFERRED;
	}

	/**
	 * How the variables imported into a subquery have been specified.
	 */
	private enum ImportScope {

		/**
		 * Imports are given via an importing {@code WITH} clause or inferred by the
		 * renderer.
		 */
		INFERRED,
		/**
		 * The given variables, and only those, are imported.
		 */
		EXPLICIT,
		/**
		 * All variables of the enclosing query are imported.
		 */
		ALL

	}

}
