/** Runs the job in Spark's local mode against the fake Ollama: no key, no network. */
class EnrichReviewsTest extends munit.FunSuite {

  test("the job asks the model once for each review, and once more for the one that fails") {
    EnrichReviews.main(Array("--fake"))
    // Four reviews, and the second attempt for the one the fake model refuses.
    assertEquals(FakeOllama.requests.get, 5)
  }
}
