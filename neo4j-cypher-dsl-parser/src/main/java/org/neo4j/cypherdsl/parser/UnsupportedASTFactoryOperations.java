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

import org.apiguardian.api.API;
import org.neo4j.cypherdsl.core.Expression;
import org.neo4j.cypherdsl.core.Labels;
import org.neo4j.cypherdsl.core.Parameter;
import org.neo4j.cypherdsl.core.PatternElement;
import org.neo4j.cypherdsl.core.QuantifiedPathPattern;
import org.neo4j.cypherdsl.core.Statement;
import org.neo4j.cypherdsl.core.Where;

import static org.apiguardian.api.API.Status.INTERNAL;

/**
 * All operations of the {@link CypherDslASTFactory} for Cypher constructs that cannot be
 * represented with the Cypher-DSL. All of them throw an
 * {@link UnsupportedOperationException}, which {@link CypherParser} turns into an
 * {@link UnsupportedCypherException}.
 *
 * @author Michael J. Simons
 * @since 2026.0.0
 */
@API(status = INTERNAL, since = "2026.0.0")
interface UnsupportedASTFactoryOperations {

	/**
	 * Message used for all administration, schema and show commands.
	 */
	String UNSUPPORTED_COMMAND = "Administration, schema and show commands are not supported by the Cypher-DSL";

	default ClauseOrReturnFactory directUseClause(InputPosition p, DatabaseName databaseName) {
		throw new UnsupportedOperationException();
	}

	default ClauseOrReturnFactory functionUseClause(InputPosition p, Expression function) {
		throw new UnsupportedOperationException();
	}

	default ClauseOrReturnFactory insertClause(InputPosition p, List<PatternElement> patternElements) {
		throw new UnsupportedOperationException();
	}

	default PatternElement insertPathPattern(List<PatternAtom> patternAtoms) {
		throw new UnsupportedOperationException();
	}

	default QuantifiedPathPattern.Quantifier fixedPathQuantifier(InputPosition p, InputPosition valuePos,
			String value) {
		throw new UnsupportedOperationException();
	}

	default Object repeatableElements(InputPosition p) {
		throw new UnsupportedOperationException();
	}

	default Object differentRelationships(InputPosition p) {
		throw new UnsupportedOperationException();
	}

	default Object subqueryInTransactionsParams(InputPosition p, Object batchParams, Object concurrencyParams,
			Object errorParams, Object reportParams) {
		throw new UnsupportedOperationException();
	}

	default Object subqueryInTransactionsBatchParameters(InputPosition p, Expression batchSize) {
		throw new UnsupportedOperationException();
	}

	default Object subqueryInTransactionsConcurrencyParameters(InputPosition p, Expression concurrency) {
		throw new UnsupportedOperationException();
	}

	default Object subqueryInTransactionsErrorParameters(InputPosition p, Object onErrorBehaviour) {
		throw new UnsupportedOperationException();
	}

	default Object subqueryInTransactionsReportParameters(InputPosition p, Expression v) {
		throw new UnsupportedOperationException();
	}

	default Labels labelWildcard(InputPosition p, boolean containsIs) {
		throw new UnsupportedOperationException();
	}

	default Expression isTyped(InputPosition p, Expression e, String typeName) {
		throw new UnsupportedOperationException();
	}

	default Expression isNotTyped(InputPosition p, Expression e, String typeName) {
		throw new UnsupportedOperationException();
	}

	default Expression isNormalized(InputPosition p, Expression e, String normalForm) {
		throw new UnsupportedOperationException();
	}

	default Expression isNotNormalized(InputPosition p, Expression e, String normalForm) {
		throw new UnsupportedOperationException();
	}

	default Expression normalizeExpression(InputPosition p, Expression i, String normalForm) {
		throw new UnsupportedOperationException();
	}

	default Parameter<?> newSensitiveStringParameter(InputPosition p, Expression v) {
		throw new UnsupportedOperationException("The Cypher-DSL does not support sensitive parameters.");
	}

	default Expression passwordExpression(InputPosition p, Expression password) {
		throw new UnsupportedOperationException();
	}

	// Administration, schema and show commands are not supported by the Cypher-DSL.
	// The parser rejects them before the factory is involved.

	default Statement useGraph(Statement command, ClauseOrReturnFactory useGraph) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default ClauseOrReturnFactory showTransactionsClause(InputPosition p, Expression ids, Where where,
			ClauseOrReturnFactory yieldClause) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default ClauseOrReturnFactory terminateTransactionsClause(InputPosition p, Expression ids, Where where,
			ClauseOrReturnFactory yieldClause) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default ClauseOrReturnFactory showSettingsClause(InputPosition p, Expression names, Where where,
			ClauseOrReturnFactory yieldClause) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default ClauseOrReturnFactory turnYieldToWith(ClauseOrReturnFactory yieldClause) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement createConstraint(InputPosition p, String constraintName, Expression expression) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement dropConstraint(InputPosition p, String name, boolean ifExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement showRoles(InputPosition p, boolean withUsers, boolean showAll, Where where) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement renameRole(InputPosition p, String fromRoleName, String toRoleName, boolean ifExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement grantRoles(InputPosition p, List<String> roles, List<String> users) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement revokeRoles(InputPosition p, List<String> roles, List<String> users) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement createUser(InputPosition p, boolean replace, boolean ifNotExists, String username) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement dropUser(InputPosition p, boolean ifExists, String username) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement renameUser(InputPosition p, String fromUserName, String toUserName, boolean ifExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement alterUser(InputPosition p, boolean ifExists, String username) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement setOwnPassword(InputPosition p, Expression currentPassword, Expression newPassword) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Object auth(String provider, InputPosition p) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Object authId(InputPosition p, Expression id) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Object password(InputPosition p, Expression password, boolean encrypted) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Object passwordChangeRequired(InputPosition p, boolean changeRequired) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement showUsers(InputPosition p, Where where, boolean withAuth) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement showSupportedPrivileges(InputPosition p, Where where) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement showAllPrivileges(InputPosition p, boolean asCommand, boolean asRevoke, Where where) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement showRolePrivileges(InputPosition p, List<String> roles, boolean asCommand, boolean asRevoke,
			Where where) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement showUserPrivileges(InputPosition p, List<String> users, boolean asCommand, boolean asRevoke,
			Where where) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Object settingQualifier(InputPosition p, List<String> settings) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Object databasePrivilegeScope(InputPosition p, List<DatabaseName> databaseNames) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement createDatabase(InputPosition p, boolean replace, DatabaseName databaseName, boolean ifNotExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement createCompositeDatabase(InputPosition p, boolean replace, DatabaseName compositeDatabaseName,
			boolean ifNotExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement dropDatabase(InputPosition p, DatabaseName databaseName, boolean ifExists, boolean composite) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement alterDatabase(InputPosition p, DatabaseName databaseName, boolean ifExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement showDatabase(InputPosition p, Where where) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement startDatabase(InputPosition p, DatabaseName databaseName) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement stopDatabase(InputPosition p, DatabaseName databaseName) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement showAliases(InputPosition p, DatabaseName aliasName, Where where) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement createLocalDatabaseAlias(InputPosition p, boolean replace, DatabaseName aliasName,
			DatabaseName targetName, boolean ifNotExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement createRemoteDatabaseAlias(InputPosition p, boolean replace, DatabaseName aliasName,
			DatabaseName targetName, boolean ifNotExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement alterLocalDatabaseAlias(InputPosition p, DatabaseName aliasName, DatabaseName targetName,
			boolean ifExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

	default Statement alterRemoteDatabaseAlias(InputPosition p, DatabaseName aliasName, DatabaseName targetName,
			boolean ifExists) {
		throw new UnsupportedOperationException(UNSUPPORTED_COMMAND);
	}

}
