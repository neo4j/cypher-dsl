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

import org.junit.jupiter.api.Test;

import static org.assertj.core.api.Assertions.assertThat;
import static org.assertj.core.api.Assertions.assertThatIllegalArgumentException;

/**
 * @author Michael J. Simons
 */
class CypherDslASTFactoryTests {

	@Test
	void isInstanceOfCheckShouldWork() {

		assertThatIllegalArgumentException().isThrownBy(() -> CypherDslASTFactory.isInstanceOf(null, null, null))
			.withMessage("Type to check against must not be null");

		assertThatIllegalArgumentException()
			.isThrownBy(() -> CypherDslASTFactory.isInstanceOf(String.class, 42, "Not the answer"))
			.withMessage("Not the answer");
	}

	@Test
	void infinityLiteralShouldWork() {

		var factory = CypherDslASTFactory.getInstance(null);
		assertThat(factory.newInfinityLiteral(null)).isEqualTo(InfinityLiteral.INSTANCE);
	}

	@Test
	void nanLiteralShouldWork() {

		var factory = CypherDslASTFactory.getInstance(null);
		assertThat(factory.newNaNLiteral(null)).isEqualTo(NaNLiteral.INSTANCE);
	}

	@Test
	void parameterLiteralNullExpressionShouldWork() {

		var factory = CypherDslASTFactory.getInstance(null);
		var parameter = factory.parameterFromSymbolicName(null);
		assertThat(parameter).isNotNull();
		assertThat(parameter.isAnon()).isTrue();
	}

	@Test
	void parameterFromExpressionShouldWork() {

		var factory = CypherDslASTFactory.getInstance(null);
		var parameter = factory.parameterFromSymbolicName(CypherParser.parseExpression("a"));
		assertThat(parameter).isNotNull();
		assertThat(parameter.isAnon()).isFalse();
	}

}
