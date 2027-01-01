package org.adk4s.structured

import munit.FunSuite
import org.adk4s.structured.core.*
import org.adk4s.structured.sap.SchemaAlignedParser
import smithy4s.schema.Schema as Smithy4sSchema

/** A response that is valid JSON keeps the text of its strings (#8). */
final class SchemaAlignedParserValidJsonSpec extends FunSuite:

  final case class Note(text: String, n: Int)
  given s4sNote: Smithy4sSchema[Note] = smithy4s.Schema.recursive {
    import smithy4s.Schema
    Schema.struct(
      Schema.string.required[Note]("text", _.text),
      Schema.int.required[Note]("n", _.n)
    )(Note.apply)
  }
  given schemaNote: Schema[Note] = Schema.instance(
    """structure Note { @required text: String  @required n: Integer }"""
  )(using s4sNote)

  private def parsed(json: String): Option[(Note, List[String])] =
    SchemaAlignedParser.parse[Note](json) match
      case ParseResult.Success(note, warnings) => Some((note, warnings))
      case ParseResult.Failure(_)              => None

  private val texts: List[String] = List(
    "src/**/*.scala and test/**/*.scala",
    "pattern [a, ] ends",
    "pattern {a, } ends",
    "use // for comments",
    "see https://llm4s.org // docs"
  )

  texts.foreach { text =>
    test(s"keeps a string holding: $text") {
      assertEquals(parsed(s"""{"text": "$text", "n": 1}""").map(_._1), Some(Note(text, 1)))
    }
  }

  test("keeps a string with an escaped quote before comment marks") {
    assertEquals(parsed("""{"text": "a \" // b", "n": 1}""").map(_._1), Some(Note("a \" // b", 1)))
  }

  test("still removes comments and trailing commas outside strings") {
    val json = "{\"text\": \"a // b\", // it's \"text\"\n /* and a\n count */ \"n\": 1, }"
    assertEquals(parsed(json).map(_._1), Some(Note("a // b", 1)))
  }
