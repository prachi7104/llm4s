package org.adk4s.record

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import cats.syntax.all.*
import fs2.io.file.Path
import munit.FunSuite
import org.adk4s.harness.testkit.DeterministicChatModel
import org.adk4s.record.canonical.CallKind
import org.llm4s.llmconnect.model.Conversation
import org.llm4s.llmconnect.model.UserMessage

import java.nio.file.Files
import java.nio.file.StandardOpenOption
import scala.jdk.CollectionConverters.*

/** recorder-sink: "assign each recorded call a monotonically increasing sequence number within its recording scope". */
@SuppressWarnings(Array("org.wartremover.warts.All"))
class RecordedSequenceSpec extends FunSuite:

  private def record(key: String, seq: Long): CallRecord =
    val payload = RecordPayload.model(ModelPayload("content", "", 0L, "", None, None, None, None, None))
    CallRecord.succeeded(SucceededRecord(key, seq, CallKind.MODEL, payload, Classification.INTERNAL))

  private def seqs(file: java.nio.file.Path): List[Long] =
    Files.readAllLines(file).asScala.toList.flatMap(l => ujson.read(l).obj.values.toList.map(_("seq").num.toLong))

  test("three recorded model calls have rising sequence numbers".fail):
    val file = Files.createTempFile("journal", ".jsonl")
    Recorder
      .file[IO](Path.fromNioPath(file))
      .use(rec =>
        DeterministicChatModel(1L, Nil).flatMap { under =>
          val model = RecordedChatModel[IO](under, rec)
          List("a", "b", "c").traverse_(q => model.generate(Conversation(Seq(UserMessage(q)))))
        }
      )
      .unsafeRunSync()
    println(s"PROBE first line => ${Files.readAllLines(file).get(0).take(200)}")
    println(s"PROBE sequence numbers in the journal => ${seqs(file)}")
    assertEquals(seqs(file), List(1L, 2L, 3L))

  test("a reopened journal goes on after its highest number".fail):
    val file = Path.fromNioPath(Files.createTempFile("journal", ".jsonl"))
    val next = Recorder.file[IO](file).use { rec =>
      // the same call twice: the spec allows a second line for a key
      List("k", "k", "l").traverse_(k => rec.nextSeq.flatMap(n => rec.record(CallKey.fromDigest(k), record(k, n))))
    } *> Recorder.file[IO](file).use(_.nextSeq)
    val n = next.unsafeRunSync()
    println(s"PROBE next number after 1, 2, 3 and a restart => $n")
    assertEquals(n, 4L)

  test("a call recorded after a cut-off line is kept".fail):
    val nio  = Files.createTempFile("journal", ".jsonl")
    val file = Path.fromNioPath(nio)
    def put(k: String): IO[Unit] = Recorder.file[IO](file).use(_.record(CallKey.fromDigest(k), record(k, 1L)))
    def has(k: String): IO[Boolean] = Recorder.file[IO](file).use(_.lookup(CallKey.fromDigest(k))).map(_.isDefined)
    val cut = IO(Files.writeString(nio, """{"succeeded":{"key":"cut","se""", StandardOpenOption.APPEND)).void
    val (before, after, later) = (put("one") *> cut *> put("two") *> put("three") *>
      (has("one"), has("two"), has("three")).tupled).unsafeRunSync()
    println(s"PROBE after a cut-off line: one=$before two=$after three=$later")
    assert(before && after && later)
