"""The prepared AD-1 fix: comments and trailing commas are removed outside strings only. Used as: fix.py SchemaAlignedParser.scala"""
import sys
p=sys.argv[1]; t=open(p,encoding='utf-8').read()
def r(a,b):
    global t
    assert t.count(a)==1,a; t=t.replace(a,b)
r('''  private def removeComments(text: String): (String, Boolean) =
    val singleLinePattern: Regex = """(?<!:)//[^\\n]*""".r
    val strippedSingle: String   = singleLinePattern.replaceAllIn(text, "")
    val singleChanged: Boolean   = strippedSingle != text

    val multiLinePattern: Regex = """/\\*[\\s\\S]*?\\*/""".r
    val strippedMulti: String   = multiLinePattern.replaceAllIn(strippedSingle, "")
    val multiChanged: Boolean   = strippedMulti != strippedSingle

    (strippedMulti, singleChanged || multiChanged)
''','''  /**
   * Remove comments outside strings. A `//` right after a colon stays, as in an unquoted URL.
   */
  private def removeComments(text: String): (String, Boolean) =
    val newText: String = dropOutsideStrings(text) { index =>
      if text.startsWith("//", index) && !text.startsWith(":", index - 1) then
        val lineEnd: Int = text.indexOf('\\n', index)
        if lineEnd < 0 then text.length else lineEnd
      else if text.startsWith("/*", index) then
        val end: Int = text.indexOf("*/", index + 2)
        if end < 0 then index else end + 2
      else index
    }
    (newText, newText != text)

  /**
   * `text` without the parts that `resumeAt` drops. It is asked at each position outside a double-quoted string, and
   * answers where to go on: the same position keeps the character, a later one drops everything before it.
   */
  private def dropOutsideStrings(text: String)(resumeAt: Int => Int): String =
    @tailrec
    def loop(index: Int, inString: Boolean, kept: StringBuilder): String =
      if index >= text.length then kept.toString
      else if inString && text.charAt(index) == '\\\\' then
        loop(index + 2, inString, kept.append(text.slice(index, index + 2)))
      else
        val next: Int = if inString then index else resumeAt(index)
        if next > index then loop(next, inString, kept)
        else
          val c: Char = text.charAt(index)
          loop(index + 1, inString != (c == '"'), kept.append(c))

    loop(0, inString = false, new StringBuilder)
''')
r('''  /**
   * Remove trailing commas before ] and }.
   */
  private def removeTrailingCommas(text: String): (String, Boolean) =
    val pattern: Regex  = """,(\\s*[}\\]])""".r
    val newText: String = pattern.replaceAllIn(text, "$1")
''','''  /**
   * Remove trailing commas before ] and }, outside strings.
   */
  private def removeTrailingCommas(text: String): (String, Boolean) =
    val newText: String = dropOutsideStrings(text) { index =>
      val next: Int = if text.charAt(index) == ',' then text.indexWhere(!_.isWhitespace, index + 1) else -1
      if next >= 0 && "]}".contains(text.charAt(next)) then index + 1 else index
    }
''')
open(p,'w',encoding='utf-8').write(t)
