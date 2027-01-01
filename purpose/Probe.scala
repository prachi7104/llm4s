import org.llm4s.config.Llm4sConfig
import org.llm4s.llmconnect.EmbeddingClient
import org.llm4s.llmconnect.model.EmbeddingRequest
import org.llm4s.llmconnect.spi.ProviderRegistry
import org.llm4s.llmconnect.model.InputPurpose
object Probe {
  def embed(texts: Seq[String]): Either[String, Seq[Seq[Double]]] = {
    val registry = ProviderRegistry.default
    (for {
      models   <- Llm4sConfig.modelRegistryService()
      config   <- Llm4sConfig.embeddings()(registry)
      model    <- Llm4sConfig.textEmbeddingModel()(registry)
      client   <- EmbeddingClient.from(config)(models, registry)
      response <- client.embed(EmbeddingRequest(texts, model).withPurpose(InputPurpose.Query))
    } yield response.embeddings.map(_.toSeq)).left.map(_.message)
  }
  def main(a: Array[String]): Unit = { val s = Fake.start(); try println("RESULT " + embed(Seq("one", "three"))) finally s.stop(0) }
}
