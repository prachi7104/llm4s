package io.gruggiero.graphstore.memory

import cats.effect.IO
import cats.syntax.all.*
import io.gruggiero.graphstore.domain.algebra.Embedder
import io.gruggiero.graphstore.domain.model.EmbeddingVector
import io.gruggiero.graphstore.episode.EpisodeProcessor
import io.gruggiero.graphstore.episode.EpisodeProcessorConfig
import io.gruggiero.graphstore.episode.ExtractedEntities
import io.gruggiero.graphstore.episode.ExtractedEntity
import io.gruggiero.graphstore.episode.ExtractedRelationship
import io.gruggiero.graphstore.episode.ExtractedRelationships
import io.gruggiero.graphstore.episode.extraction.Extractor
import io.gruggiero.graphstore.neo4j.testkit.InMemoryGraphStore
import io.gruggiero.graphstore.search.HybridSearch
import io.gruggiero.graphstore.temporal.TemporalInvalidation
import org.adk4s.core.component.RetrieverConfig
import org.adk4s.memory.Episode
import org.adk4s.memory.MemoryHit
import org.adk4s.memory.MemoryRetriever
import org.adk4s.memory.SourceType
import org.adk4s.memory.TemporalScope
import org.adk4s.structured.core.Prompt
import org.adk4s.structured.core.Schema

import java.time.Instant

/** What an agent reads after `recall`: the remembered fact and when it was true, as `MemoryHit`
  * describes them. Alice works at Acme from `taught`, and at Beta from `changed`.
  */
final class RecallTextTest extends munit.CatsEffectSuite:

  private val taught = Instant.parse("2025-01-01T00:00:00Z")
  private val between = Instant.parse("2025-03-01T00:00:00Z")
  private val changed = Instant.parse("2025-06-01T00:00:00Z")

  private val embedder: Embedder[IO] = new Embedder[IO]:
    def embed(text: String): IO[EmbeddingVector] = IO.pure(EmbeddingVector(Vector(1f, 0f)))
    def embedBatch(texts: List[String]): IO[List[EmbeddingVector]] = texts.traverse(embed)
    def dimension: Int = 2

  private def episode(employer: String, at: Instant): Episode =
    Episode(s"Alice works at $employer", SourceType.Conversation, at, None, Map.empty)

  private def memory: IO[GraphStoreMemory[IO]] =
    for
      store <- InMemoryGraphStore[IO]()
      processor = EpisodeProcessor[IO](
        new Extractor[IO](new EmployerStub),
        embedder,
        store,
        TemporalInvalidation[IO](store),
        EpisodeProcessorConfig()
      )
      remembered = GraphStoreMemory[IO](processor, HybridSearch[IO](store, embedder))
      _ <- remembered.remember(episode("Acme", taught))
      _ <- remembered.remember(episode("Beta", changed))
    yield remembered

  private def says(text: String, employer: String): Boolean =
    text.contains("Alice") && text.contains(employer)

  private def scoped: IO[List[MemoryHit]] =
    memory.flatMap(_.recall("Alice", 5, Some(TemporalScope(between))))

  test("MemoryRetriever gives the agent the fact that is true now"):
    for
      remembered <- memory
      documents <- MemoryRetriever[IO](remembered).retrieve("Alice", RetrieverConfig())
      contents = documents.map(_.content)
    yield
      assert(contents.exists(says(_, "Beta")), contents)
      assert(!contents.exists(says(_, "Acme")), contents)

  test("recall at an earlier date gives the fact that was true then"):
    scoped.map { hits =>
      val texts = hits.map(_.text)
      assert(texts.exists(says(_, "Acme")), texts)
      assert(!texts.exists(says(_, "Beta")), texts)
    }

  test("a recalled fact says from when until when it was true"):
    scoped.map { hits =>
      val windows = hits.map(hit => (hit.validFrom, hit.validTo))
      assert(windows.contains((Some(taught), Some(changed))), windows)
    }

/** Extracts "Alice works at X" as Alice, X and the relationship between them. */
@SuppressWarnings(Array("org.wartremover.warts.AsInstanceOf"))
private class EmployerStub extends StubStructuredLLM:
  override def complete[A](prompt: Prompt)(using ev: Schema[A]): IO[A] =
    val messages = prompt.conversation.messages.map(_.content)
    val employer = if messages.lastOption.exists(_.contains("Acme")) then "Acme" else "Beta"
    def entity(name: String): ExtractedEntity =
      ExtractedEntity(
        name = name,
        entityType = "Entity",
        properties = Some(Map("name" -> name)),
        confidence = Some(1.0)
      )
    IO.delay {
      if messages.headOption.exists(_.contains("relationships")) then
        ExtractedRelationships(
          List(
            ExtractedRelationship(
              subject = "Alice",
              predicate = "works_at",
              _object = employer,
              confidence = Some(1.0)
            )
          )
        ).asInstanceOf[A]
      else ExtractedEntities(List(entity("Alice"), entity(employer))).asInstanceOf[A]
    }
