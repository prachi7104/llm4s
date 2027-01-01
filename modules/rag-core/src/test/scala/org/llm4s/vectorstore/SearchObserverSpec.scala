package org.llm4s.vectorstore

import org.llm4s.error.{ LLMError, ProcessingError, ValidationError }
import org.llm4s.types.Result
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

import scala.concurrent.duration.*
import scala.util.Try

/** What a [[SearchObserver]] is told about each search of a hybrid search (#4293), and what [[SearchRecord]] keeps. */
class SearchObserverSpec extends AnyFlatSpec with Matchers {

  private val outage: LLMError  = ProcessingError("search", "connection refused")
  private val refusal: LLMError = ValidationError("filter", "this store does not compare numbers")
  private val fused             = Seq(FusionStrategy.RRF(), FusionStrategy.WeightedScore())
  private val embedding         = Array(1f, 0f)

  /** Two vector hits and three keyword hits, one of them found by both. */
  private val vectorHits  = Seq("both", "v").map(id => ScoredRecord(VectorRecord(id, embedding, Some(id)), 0.9))
  private val keywordHits = Seq("both", "k1", "k2").map(id => KeywordSearchResult(id, id, 1.0))

  /** The observed search's result, and what was recorded. */
  private def observe(
    strategy: FusionStrategy,
    vector: => Result[Seq[ScoredRecord]] = Right(vectorHits),
    keyword: => Result[Seq[KeywordSearchResult]] = Right(keywordHits),
    policy: LegFailurePolicy = LegFailurePolicy.Degrade,
    topK: Int = 2
  ): (Result[Seq[String]], SearchRecord) = {
    val record = new SearchRecord
    val result = searcher(vector, keyword, policy).observed(embedding, "hit", topK, strategy, None, record)
    (result.map(_.map(_.id)), record)
  }

  "A fused search" should "report what each search returned before fusion, and the fusion" in
    fused.foreach { strategy =>
      withClue(strategy) {
        val (result, record) = observe(strategy)

        result.map(_.size) shouldBe Right(2)
        record.candidates(SearchLeg.Vector) shouldBe Some(Right(2))
        record.candidates(SearchLeg.Keyword) shouldBe Some(Right(3))
        record.fusionDuration shouldBe defined
      }
    }

  it should "report a search that found nothing as no candidates, not as a failure" in {
    val (result, record) = observe(FusionStrategy.RRF(), keyword = Right(Nil))

    result.map(_.toSet) shouldBe Right(Set("both", "v"))
    record.candidates(SearchLeg.Keyword) shouldBe Some(Right(0))
  }

  it should "report the failed search also when it answers from the other one" in
    fused.foreach { strategy =>
      withClue(strategy) {
        val (noKeywords, first) = observe(strategy, keyword = Left(outage))
        noKeywords.isRight shouldBe true
        first.candidates(SearchLeg.Vector) shouldBe Some(Right(2))
        first.candidates(SearchLeg.Keyword) shouldBe Some(Left(outage))

        val (noVectors, second) = observe(strategy, vector = Left(outage))
        noVectors.isRight shouldBe true
        second.candidates(SearchLeg.Vector) shouldBe Some(Left(outage))
        second.candidates(SearchLeg.Keyword) shouldBe Some(Right(3))
      }
    }

  it should "report no fusion when the failure ends the search: under Fail, and for a refused filter" in
    Seq(outage -> LegFailurePolicy.Fail, refusal -> LegFailurePolicy.Degrade).foreach { case (error, policy) =>
      withClue(s"$error, $policy") {
        val (result, record) = observe(FusionStrategy.RRF(), keyword = Left(error), policy = policy)

        result shouldBe Left(error)
        record.candidates(SearchLeg.Vector) shouldBe Some(Right(2))
        record.candidates(SearchLeg.Keyword) shouldBe Some(Left(error))
        record.fusionDuration shouldBe None
      }
    }

  "A search of one kind" should "report that search only, and no fusion" in {
    val (vectors, vectorRecord) = observe(FusionStrategy.VectorOnly)
    vectors shouldBe Right(Seq("both", "v"))
    vectorRecord.candidates(SearchLeg.Vector) shouldBe Some(Right(2))
    vectorRecord.candidates(SearchLeg.Keyword) shouldBe None
    vectorRecord.duration(SearchLeg.Keyword) shouldBe None
    vectorRecord.fusionDuration shouldBe None

    val (keywords, keywordRecord) = observe(FusionStrategy.KeywordOnly)
    keywords shouldBe Right(Seq("both", "k1", "k2"))
    keywordRecord.candidates(SearchLeg.Vector) shouldBe None
    keywordRecord.candidates(SearchLeg.Keyword) shouldBe Some(Right(3))
    keywordRecord.fusionDuration shouldBe None
  }

  "An observed search" should "return what `search` returns" in
    (fused ++ Seq(FusionStrategy.VectorOnly, FusionStrategy.KeywordOnly)).foreach { strategy =>
      withClue(strategy) {
        val plain = searcher(Right(vectorHits), Right(keywordHits), LegFailurePolicy.Degrade)
          .search(embedding, "hit", 2, strategy)
        observe(strategy)._1 shouldBe plain.map(_.map(_.id))
      }
    }

  "A SearchRecord" should "time each search apart" in {
    val (_, record) = observe(FusionStrategy.RRF(), vector = { Thread.sleep(60); Right(vectorHits) })

    record.duration(SearchLeg.Vector).get should be >= 50.millis
    record.duration(SearchLeg.Keyword).get should be < record.duration(SearchLeg.Vector).get
  }

  it should "keep the time and the error of a store that throws, and let the same exception out" in {
    val thrown = new IllegalStateException("store bug")
    val record = new SearchRecord
    val search = searcher(throw thrown, Right(keywordHits), LegFailurePolicy.Degrade)

    val outcome = Try(search.observed(embedding, "hit", 2, FusionStrategy.RRF(), None, record))

    (outcome.failed.get should be).theSameInstanceAs(thrown)
    record.candidates(SearchLeg.Vector).get.isLeft shouldBe true
    record.duration(SearchLeg.Vector) shouldBe defined
    record.candidates(SearchLeg.Keyword) shouldBe None
  }

  it should "let an interruption out unrecorded" in {
    val record = new SearchRecord

    an[InterruptedException] should be thrownBy
      record.leg[String](SearchLeg.Vector)(throw new InterruptedException("stop"))
    record.candidates(SearchLeg.Vector) shouldBe None
  }

  private def searcher(
    vector: => Result[Seq[ScoredRecord]],
    keyword: => Result[Seq[KeywordSearchResult]],
    policy: LegFailurePolicy
  ): HybridSearcher =
    HybridSearcher(new Vectors(vector), new Keywords(keyword)).withLegFailurePolicy(policy)

  private def unused: Nothing = fail("only the searches are expected")

  private class Vectors(found: => Result[Seq[ScoredRecord]]) extends VectorStore {
    def search(queryVector: Array[Float], topK: Int, filter: Option[MetadataFilter]): Result[Seq[ScoredRecord]] = found
    def upsert(record: VectorRecord): Result[Unit]                                                              = unused
    def upsertBatch(records: Seq[VectorRecord]): Result[Unit]                                                   = unused
    def get(id: String): Result[Option[VectorRecord]]                                                           = unused
    def getBatch(ids: Seq[String]): Result[Seq[VectorRecord]]                                                   = unused
    def delete(id: String): Result[Unit]                                                                        = unused
    def deleteBatch(ids: Seq[String]): Result[Unit]                                                             = unused
    def deleteByPrefix(prefix: String): Result[Long]                                                            = unused
    def deleteByFilter(filter: MetadataFilter): Result[Long]                                                    = unused
    def count(filter: Option[MetadataFilter]): Result[Long]                                                     = unused
    def list(limit: Int, offset: Int, filter: Option[MetadataFilter]): Result[Seq[VectorRecord]]                = unused
    def clear(): Result[Unit]                                                                                   = unused
    def stats(): Result[VectorStoreStats]                                                                       = unused
    def close(): Unit                                                                                           = ()
  }

  private class Keywords(found: => Result[Seq[KeywordSearchResult]]) extends KeywordIndex {
    def search(query: String, topK: Int, filter: Option[MetadataFilter]): Result[Seq[KeywordSearchResult]] = found
    def searchWithHighlights(
      query: String,
      topK: Int,
      snippetLength: Int,
      filter: Option[MetadataFilter]
    ): Result[Seq[KeywordSearchResult]] = found
    def index(doc: KeywordDocument): Result[Unit]            = unused
    def indexBatch(docs: Seq[KeywordDocument]): Result[Unit] = unused
    def get(id: String): Result[Option[KeywordDocument]]     = unused
    def delete(id: String): Result[Unit]                     = unused
    def deleteBatch(ids: Seq[String]): Result[Unit]          = unused
    def deleteByPrefix(prefix: String): Result[Long]         = unused
    def count(): Result[Long]                                = unused
    def clear(): Result[Unit]                                = unused
    def stats(): Result[KeywordIndexStats]                   = unused
    def close(): Unit                                        = ()
  }
}
