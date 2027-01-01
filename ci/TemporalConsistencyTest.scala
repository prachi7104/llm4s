package io.gruggiero.graphstore.memory

import cats.effect.IO
import cats.syntax.all.*
import io.gruggiero.graphstore.domain.algebra.Direction
import io.gruggiero.graphstore.domain.algebra.Embedder
import io.gruggiero.graphstore.domain.model.*
import io.gruggiero.graphstore.episode.EpisodeProcessor
import io.gruggiero.graphstore.episode.EpisodeProcessorConfig
import io.gruggiero.graphstore.episode.extraction.Extractor
import io.gruggiero.graphstore.neo4j.testkit.InMemoryGraphStore
import io.gruggiero.graphstore.search.HybridSearch
import io.gruggiero.graphstore.temporal.TemporalInvalidation
import org.adk4s.core.component.RetrieverConfig
import org.adk4s.memory.Episode as ApiEpisode
import org.adk4s.memory.MemoryRetriever
import org.adk4s.memory.SourceType as ApiSource

import java.time.Instant

/** Synthetic facts only. A test tagged `.fail` states what we would expect and passes while the code differs. */
@SuppressWarnings(Array("org.wartremover.warts.All"))
final class TemporalConsistencyTest extends munit.CatsEffectSuite:

  private final case class Fact(target: String, from: String)
  private val acme = Fact("Acme", "2025-01-01T00:00:00Z")
  private val beta = Fact("Beta", "2025-06-01T00:00:00Z")
  private val gamma = Fact("Gamma", "2025-09-01T00:00:00Z")
  private val dates = List("2025-03-01T00:00:00Z", "2025-07-01T00:00:00Z", "2025-10-01T00:00:00Z")

  /** Ingests each fact as `EpisodeProcessor` does, one episode each; then the employers at each date. */
  private def timeline(facts: List[Fact], relation: String = "works_at"): IO[List[List[String]]] =
    for
      store <- InMemoryGraphStore[IO]()
      invalidation = TemporalInvalidation[IO](store)
      _ <- facts.traverse_ { fact =>
        val at = Instant.parse(fact.from)
        val edge = TemporalEdge
          .create(NodeId("alice"), NodeId(fact.target), relation, at, None, None, None)
        invalidation.findAndInvalidateConflicts(edge, at) *> store.createEdges(List(edge))
      }
      found <- dates.traverse(d => store.edgesAt(NodeId("alice"), Instant.parse(d)))
    yield found.map(_.map(_.targetId.value).distinct.sorted)

  private val inOrder = List(List("Acme"), List("Beta"), List("Gamma"))

  test("documented: facts in order, each closes the one before"):
    timeline(List(acme, beta, gamma)).assertEquals(inOrder)

  test("documented: an earlier date still shows the earlier fact"):
    timeline(List(acme, beta)).assertEquals(List(List("Acme"), List("Beta"), List("Beta")))

  test("documented: the same fact twice closes nothing"):
    timeline(List(acme, acme.copy(from = beta.from))).assertEquals(List.fill(3)(List("Acme")))

  test("documented: a relationship that is not exclusive keeps both"):
    timeline(List(acme, beta), "knows").map(_.lift(2)).assertEquals(Some(List("Acme", "Beta")))

  test("open question, issue 2: an older fact that arrives last ends where the next one starts".fail):
    timeline(List(beta, acme)).assertEquals(List(List("Acme"), List("Beta"), List("Beta")))

  test("open question, issue 2: every order of three facts gives the same timeline".fail):
    List(acme, beta, gamma).permutations.toList.traverse(timeline(_)).map(_.distinct).assertEquals(List(inOrder))

  test("open question, issue 2: at most one employer at any date, in every order".fail):
    List(acme, beta, gamma).permutations.toList
      .traverse(timeline(_))
      .map(all => assert(all.flatten.forall(_.sizeIs <= 1), all.mkString("\n")))

  test("open question: neighbors leaves out a relationship that has ended".fail):
    val from = Instant.parse(acme.from)
    val edge = TemporalEdge.create(NodeId("alice"), NodeId("Acme"), "works_at", from, None, None, None)
    for
      store <- InMemoryGraphStore[IO]()
      _ <- store.createNodes(List("alice", "Acme").map(id => Node.create(NodeId(id), Set("Entity"), Map.empty)))
      _ <- store.createEdges(List(edge)) *> store.invalidateEdge(edge.id, Instant.parse(beta.from))
      now <- store.neighbors(NodeId("alice"), None, Direction.Outgoing)
    yield assertEquals(now.map(_.id.value), Nil)

  private def memory: IO[GraphStoreMemory[IO]] =
    val embedder: Embedder[IO] = new Embedder[IO]:
      def embed(text: String): IO[EmbeddingVector] = IO.pure(EmbeddingVector(Vector(1f, 0f)))
      def embedBatch(texts: List[String]): IO[List[EmbeddingVector]] = texts.traverse(embed)
      def dimension: Int = 2
    InMemoryGraphStore[IO]().map { store =>
      val processor = EpisodeProcessor[IO](
        new Extractor[IO](new StubStructuredLLM),
        embedder,
        store,
        TemporalInvalidation[IO](store),
        EpisodeProcessorConfig()
      )
      GraphStoreMemory[IO](processor, HybridSearch[IO](store, embedder))
    }

  private val alice = ApiEpisode(
    content = "Alice works at Acme",
    sourceType = ApiSource.Conversation,
    timestamp = Instant.parse(acme.from),
    groupId = None,
    metadata = Map.empty
  )

  private def recalled: IO[String] =
    for
      m <- memory
      _ <- m.remember(alice)
      hits <- m.recall("Alice", 5, None)
    yield hits.headOption.map(_.text).getOrElse(fail("nothing recalled"))

  test("a document retrieved for the agent says what was remembered".fail):
    for
      m <- memory
      _ <- m.remember(alice)
      docs <- MemoryRetriever[IO](m).retrieve("Alice", RetrieverConfig())
      _ <- IO.println(s"PROBE document => ${docs.map(_.content)}")
    yield assert(docs.exists(_.content.contains("Acme")), docs.toString)

  test("today: a recalled memory's text is the ranking explanation"):
    recalled.map(text => assert(text.startsWith("fused="), text))

  test("MemoryHit's contract: the text says what was remembered".fail):
    recalled.map(text => assert(text.contains("Acme"), text))
