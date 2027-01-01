import com.sun.net.httpserver.{HttpExchange, HttpServer}
import java.net.InetSocketAddress

/** A stand-in for Ollama's /api/embeddings: the vector is the prompt's request length and 1. */
object Fake {
  def start(): HttpServer = {
    val s = HttpServer.create(new InetSocketAddress("localhost", 0), 0)
    s.createContext("/", (x: HttpExchange) => {
      val n = x.getRequestBody.readAllBytes().length
      val b = s"""{"embedding":[$n.0,1.0]}""".getBytes("UTF-8")
      x.getResponseHeaders.add("Content-Type", "application/json")
      x.sendResponseHeaders(200, b.length.toLong); x.getResponseBody.write(b); x.close()
    })
    s.start()
    System.setProperty("llm4s.embeddings.model", "ollama/nomic-embed-text")
    System.setProperty("llm4s.embeddings.ollama.baseUrl", s"http://localhost:${s.getAddress.getPort}")
    com.typesafe.config.ConfigFactory.invalidateCaches()
    s
  }
}
