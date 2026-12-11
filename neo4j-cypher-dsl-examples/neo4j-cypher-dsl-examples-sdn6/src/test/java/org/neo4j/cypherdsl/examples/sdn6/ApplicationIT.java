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
package org.neo4j.cypherdsl.examples.sdn6;

import java.io.IOException;
import java.io.InputStreamReader;
import java.time.ZoneId;
import java.time.ZonedDateTime;
import java.util.List;
import java.util.Optional;
import java.util.regex.Pattern;

import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledIf;
import org.neo4j.cypherdsl.core.Cypher;
import org.neo4j.cypherdsl.examples.sdn6.movies.GenreRepository;
import org.neo4j.cypherdsl.examples.sdn6.movies.Genre_;
import org.neo4j.cypherdsl.examples.sdn6.movies.Movie;
import org.neo4j.cypherdsl.examples.sdn6.movies.NewPersonCmd;
import org.neo4j.cypherdsl.examples.sdn6.movies.Person;
import org.neo4j.cypherdsl.examples.sdn6.movies.PersonDetails;
import org.neo4j.driver.AuthTokens;
import org.neo4j.driver.GraphDatabase;
import org.testcontainers.junit.jupiter.Container;
import org.testcontainers.junit.jupiter.Testcontainers;
import org.testcontainers.neo4j.Neo4jContainer;

import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.boot.resttestclient.autoconfigure.AutoConfigureRestTestClient;
import org.springframework.boot.test.context.SpringBootTest;
import org.springframework.boot.test.context.SpringBootTest.WebEnvironment;
import org.springframework.core.ParameterizedTypeReference;
import org.springframework.core.io.DefaultResourceLoader;
import org.springframework.core.io.ResourceLoader;
import org.springframework.data.neo4j.repository.config.EnableNeo4jRepositories;
import org.springframework.http.MediaType;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;
import org.springframework.test.web.servlet.client.RestTestClient;
import org.springframework.util.FileCopyUtils;

import static org.assertj.core.api.Assertions.assertThat;

/**
 * @author Michael J. Simons
 */
@SpringBootTest(webEnvironment = WebEnvironment.RANDOM_PORT)
@EnabledIf("is606OrHigher")
@Testcontainers(disabledWithoutDocker = true)
@AutoConfigureRestTestClient
class ApplicationIT {

	@Container
	private static final Neo4jContainer neo4j = new Neo4jContainer(
			"neo4j:%s".formatted(System.getProperty("neo4j.version")))
		.withReuse(true);

	@SuppressWarnings("unused") // It is used via {@code @EnableIf}
	static boolean is606OrHigher() {
		String version = Optional.of(EnableNeo4jRepositories.class)
			.map(Class::getPackage)
			.map(Package::getImplementationVersion)
			.map(String::trim)
			.filter(v -> !v.isEmpty())
			.orElse("0");
		var matcher = Pattern.compile("(\\d+)\\.(\\d+)\\.(\\d+)(?:.*)").matcher(version);
		return matcher.matches() && Integer.parseInt(matcher.group(1)) >= 6
				&& (Integer.parseInt(matcher.group(2)) == 0 && Integer.parseInt(matcher.group(3)) >= 6
						|| Integer.parseInt(matcher.group(2)) >= 1);
	}

	@BeforeAll
	static void loadMovies() throws IOException {
		ResourceLoader r = new DefaultResourceLoader();
		try (var in = new InputStreamReader(r.getResource("classpath:movies.cypher").getInputStream());
				var driver = GraphDatabase.driver(neo4j.getBoltUrl(),
						AuthTokens.basic("neo4j", neo4j.getAdminPassword()));
				var session = driver.session()) {
			var movies = FileCopyUtils.copyToString(in);
			session.run(movies);
		}
	}

	@SuppressWarnings("unused") // Used via Spring magic
	@DynamicPropertySource
	static void neo4jProperties(DynamicPropertyRegistry registry) {
		registry.add("spring.neo4j.uri=", neo4j::getBoltUrl);
		registry.add("spring.neo4j.authentication.username", () -> "neo4j");
		registry.add("spring.neo4j.authentication.password", () -> neo4j.getAdminPassword());
	}

	@Test
	@DisplayName("Retrieving mapped objects sorted by a static field.")
	void getMoviesShouldWork(@Autowired RestTestClient client) {

		var movies = client.get()
			.uri("/api/movies")
			.exchange()
			.expectStatus()
			.isOk()
			.expectBody(new ParameterizedTypeReference<List<Movie>>() {
			})
			.returnResult()
			.getResponseBody();
		assertThat(movies).hasSize(38).element(0).extracting(Movie::getTitle).isEqualTo("A Few Good Men");
		assertThat(movies).last().extracting(Movie::getTitle).isEqualTo("You've Got Mail");
	}

	@Test
	@DisplayName("Running a complex query via the Neo4j template itself.")
	void getRelatedToShouldWork(@Autowired RestTestClient client) {

		var movies = client.get()
			.uri("/api/movies/relatedTo/{name}", "Tom Hanks")
			.exchange()
			.expectStatus()
			.isOk()
			.expectBody(new ParameterizedTypeReference<List<Movie>>() {
			})
			.returnResult()
			.getResponseBody();
		assertThat(movies).extracting(Movie::getTitle)
			.containsAll(List.of("A League of Their Own", "Apollo 13", "Cast Away", "Charlie Wilson's War",
					"Cloud Atlas", "Joe Versus the Volcano", "Sleepless in Seattle", "That Thing You Do",
					"The Da Vinci Code", "The Green Mile", "The Polar Express", "You've Got Mail"));
	}

	@Test
	@DisplayName("Running a complex query for a projection via the Cypher DSL executor")
	void getDetailsShouldWork(@Autowired RestTestClient client) {

		var details = client.get()
			.uri("/api/people/details/{name}", "Tom Hanks")
			.exchange()
			.expectStatus()
			.isOk()
			.expectBody(PersonDetails.class)
			.returnResult()
			.getResponseBody();

		assertThat(details).isNotNull();
		assertThat(details.getName()).isEqualTo("Tom Hanks");
		assertThat(details.getActedIn()).hasSize(12);
		assertThat(details.getDirected()).extracting(Movie::getTitle).containsExactly("That Thing You Do");
		assertThat(details.getRelated()).hasSize(35);
		assertThat(details.getBorn()).isEqualTo(1956);
	}

	@Test
	@DisplayName("Using conditions pt1.")
	void findPeopleBornInThe70tiesOrShouldWork1(@Autowired RestTestClient client) {

		var people = client.get()
			.uri("/api/people/findPeopleBornInThe70tiesOr")
			.exchange()
			.expectStatus()
			.isOk()
			.expectBody(new ParameterizedTypeReference<List<Person>>() {
			})
			.returnResult()
			.getResponseBody();
		assertThat(people).hasSize(17);
	}

	@Test
	@DisplayName("Using conditions pt2.")
	void findPeopleBornInThe70tiesOrShouldWork2(@Autowired RestTestClient client) {

		var people = client.get()
			.uri("/api/people/findPeopleBornInThe70tiesOr?name={name}", "Natalie Portman")
			.exchange()
			.expectStatus()
			.isOk()
			.expectBody(new ParameterizedTypeReference<List<Person>>() {
			})
			.returnResult()
			.getResponseBody();
		assertThat(people).hasSize(18);
	}

	@Test
	@DisplayName("Using conditions pt3.")
	void findPeopleBornAfterThe70tiesShouldWork(@Autowired RestTestClient client) {

		// tag::exchange1[]
		var people = client.get()
			.uri("/api/people/v1/findPeopleBornAfterThe70ties?conditions={conditions}",
					"person.name contains \"Ricci\" OR person.name ends with 'Hirsch'")
			.exchange()
			.expectStatus()
			.isOk()
			.expectBody(new ParameterizedTypeReference<List<Person>>() {
			})
			.returnResult()
			.getResponseBody();
		// end::exchange1[]
		assertThat(people).hasSize(2);
	}

	@Test
	@DisplayName("Using conditions pt4.")
	void findPeopleBornAfterThe70tiesV2ShouldWork(@Autowired RestTestClient client) {

		var people = client.get()
			.uri("/api/people/v2/findPeopleBornAfterThe70ties?conditions={conditions}",
					"name contains \"Ricci\" OR name ends with 'Hirsch'")
			.exchange()
			.expectStatus()
			.isOk()
			.expectBody(new ParameterizedTypeReference<List<Person>>() {
			})
			.returnResult()
			.getResponseBody();
		assertThat(people).hasSize(2);
	}

	@Test
	@DisplayName("Using parameters")
	void usingTemporalsAsParameterShouldWork(@Autowired RestTestClient client) {

		var dob = ZonedDateTime.of(1990, 10, 31, 23, 42, 0, 0, ZoneId.of("Europe/Berlin"));
		var result = client.post()
			.uri("/api/people/createNewPerson")
			.contentType(MediaType.APPLICATION_JSON)
			.body(new NewPersonCmd("Liv Lisa Fries", dob))
			.exchange()
			.expectStatus()
			.isOk()
			.expectBody(Person.class)
			.returnResult()
			.getResponseBody();

		assertThat(result.getBorn()).isEqualTo(1990);
		assertThat(result.getDob()).isEqualTo(dob);
	}

	@Test // GH-315
	void usingCypherDSLExecutor(@Autowired GenreRepository genreRepository) {

		var genreModel = Genre_.GENRE.withProperties(Genre_.GENRE.NAME, Cypher.literalOf("Comedy"));
		var byStatment = Cypher.merge(genreModel)
			.onCreate()
			.set(genreModel.ID.to(Cypher.randomUUID()))
			.returning(genreModel)
			.build();
		var newGenre = genreRepository.findOne(byStatment);
		assertThat(newGenre).hasValueSatisfying(genre -> {
			assertThat(genre.getId()).isNotNull();
			assertThat(genre.getName()).isEqualTo("Comedy");
		});
	}

}
