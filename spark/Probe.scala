import org.llm4s.config.Llm4sConfig
import org.llm4s.llmconnect.EmbeddingClient
import org.llm4s.llmconnect.model.EmbeddingRequest
import org.llm4s.llmconnect.spi.ProviderRegistry
import org.apache.spark.sql.SparkSession
final case class Doc(id: Int, text: String)
final case class Embedded(id: Int, vector: Option[Seq[Double]], error: Option[String])
object Probe {
  def embed(texts: Seq[String]): Either[String, Seq[Seq[Double]]] = {
    val registry = ProviderRegistry.default
    (for {
      models   <- Llm4sConfig.modelRegistryService()
      config   <- Llm4sConfig.embeddings()(registry)
      model    <- Llm4sConfig.textEmbeddingModel()(registry)
      client   <- EmbeddingClient.from(config)(models, registry)
      response <- client.embed(EmbeddingRequest(texts, model))
    } yield response.embeddings.map(_.toSeq)).left.map(_.message)
  }
  def main(a: Array[String]): Unit = {
    val s = Fake.start()
    val spark = SparkSession.builder().appName("embed").master("local[2]").getOrCreate()
    spark.sparkContext.setLogLevel("WARN")
    import spark.implicits._
    try {
      val rows = Seq(Doc(1, "one"), Doc(2, "three"), Doc(3, "seventeen")).toDS().repartition(2).mapPartitions { docs =>
        val batch = docs.toList
        embed(batch.map(_.text)) match {
          case Right(vs) => batch.zip(vs).map { case (d, v) => Embedded(d.id, Some(v), None) }.iterator
          case Left(e)   => batch.map(d => Embedded(d.id, None, Some(e))).iterator
        }
      }.orderBy("id").collect()
      println("RESULT " + rows.mkString(" | "))
    } finally { spark.stop(); s.stop(0) }
  }
}
