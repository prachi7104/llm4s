package org.adk4s.eval

import cats.effect.IO
import cats.effect.unsafe.implicits.global
import munit.FunSuite

import java.nio.file.Files

/** Each line 2 is valid JSON that does not match the schema. The eval-core spec asks for the line and the cause. */
@SuppressWarnings(Array("org.wartremover.warts.All"))
class DatasetLineNumberSpec extends FunSuite:

  private def error(line: String): String =
    val file = Files.createTempFile("dataset", ".jsonl")
    val _    = Files.writeString(file, s"""{"input":"a","gold":1}\n$line\n""")
    val message = Dataset.fromJsonl[IO, String, Int](file.toString).attempt.unsafeRunSync() match
      case Left(e)     => s"${e.getClass.getSimpleName}: ${e.getMessage}"
      case Right(rows) => s"no error, ${rows.size} rows"
    println(s"PROBE $line => $message")
    message

  private def named(message: String): Unit = assert(message.contains("Schema mismatch at line 2"), message)

  test("control: a missing field")(named(error("""{"input":"b"}""")))
  test("gold of the wrong type".fail)(named(error("""{"input":"b","gold":"one"}""")))
  test("a number as id".fail)(named(error("""{"input":"b","gold":1,"id":2}""")))
  test("a number in meta".fail)(named(error("""{"input":"b","gold":1,"meta":{"page":3}}""")))
