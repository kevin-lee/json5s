package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.MaxDepth
import json5s.internal.SimpleReader.Failure

import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}

object ReadKeySpec extends Properties {

  private val bothRules: List[Rules] = List(Rules.json, Rules.json5)

  override def tests: List[Test] = List(
    property("keys of JSON", testKeys(Rules.json)),
    property("keys of JSON5", testKeys(Rules.json5)),
    property("a lookup finds the full name only", testLookup),
    property("names with the same first and last bytes", testAlike),
    example("each form of a key", testForms),
    example("names of 0 to 40 characters, and names that differ in one of them", testLengths),
    example("a key without quotes is not a name that has other characters", testNotIdentifiers),
    example("half of a surrogate pair is not a question mark", testHalfPair),
    example("no names", testNoNames),
    example("the number of a field is its place", testMany),
    example("every character in a key without quotes", testCharacters),
    example("every escape in a key without quotes", testEscapes),
    example("malformed names and escapes", testMalformed),
    example("white space between a key and its colon", testSpace),
    example("a long name", testLongName),
    example("names that each JavaScript object has", testPropertyNames),
  )

  private def open(input: Array[Byte], rules: Rules): Reader = {
    val reader = new Reader
    reader.load(input, 0, input.length, rules, MaxDepth(1))
    val _      = reader.openObject()
    reader
  }

  private def attempt[A](run: => A): Either[Failure, A] =
    try Right(run)
    catch {
      case failure: ReadFailure => Left(Failure(failure.position, failure.getMessage))
    }

  /** The key, and the place of its value. */
  private def readKey(input: Array[Byte], rules: Rules): Either[Failure, (String, Int)] = {
    val reader = open(input, rules)
    attempt((reader.readKey(), reader.position))
  }

  private def lookUp(input: Array[Byte], rules: Rules, names: String*): Either[Failure, (Int, Int)] = {
    val reader = open(input, rules)
    attempt((reader.readKey(new Keys(names.toArray)), reader.position))
  }

  private def document(key: String): Array[Byte] = s"{$key:1}".getBytes(UTF_8)

  private def testKeys(rules: Rules): Property =
    for {
      key    <- DocumentGens.key(rules).log("key")
      others <- DocumentGens.key(rules).map(_.name).list(Range.linear(0, 6)).log("others")
      place  <- Gen.int(Range.linear(0, others.length)).log("place")
      space  <- (if (rules == Rules.json) DocumentGens.space else DocumentGens.json5Space).log("space")
    } yield {
      val input = document(key.text + space)
      val names = others.filter(_ != key.name).distinct
      val at    = Math.min(place, names.length)
      val value = input.length - 2
      Result.all(
        List(
          readKey(input, rules) ==== Right((key.name, value)),
          lookUp(input, rules, (names.take(at) ++ List(key.name) ++ names.drop(at))*) ==== Right((at, value)),
          lookUp(input, rules, names*) ==== Right((-1, value)),
        )
      )
    }

  private def shortName: Gen[String] =
    Gen.string(Gen.element1('a', 'b', 'A'), Range.linear(0, 20))

  def testLookup: Property =
    for {
      names <- shortName.list(Range.linear(0, 40)).log("names")
      key   <- Gen.choice1(shortName, Gen.element1("", names*)).log("key")
    } yield {
      val declared = names.distinct
      Result.all(
        bothRules.map(rules =>
          lookUp(document(s"\"$key\""), rules, declared*).map(_._1) ==== Right(declared.indexOf(key))
        )
      )
    }

  /** The hash of these names is the same, because they differ only in the middle. */
  def testAlike: Property =
    for {
      middles <- Gen.string(Gen.element1('a', 'b'), Range.singleton(9)).list(Range.linear(1, 30)).log("middles")
      key     <- Gen.string(Gen.element1('a', 'b'), Range.singleton(9)).log("key")
    } yield {
      val names = middles.distinct.map(middle => s"12345678${middle}87654321")
      val name  = s"12345678${key}87654321"
      Result.all(
        List(s"\"$name\"", s"'$name'").map(text =>
          lookUp(document(text), Rules.json5, names*).map(_._1) ==== Right(names.indexOf(name))
        )
      )
    }

  def testForms: Result =
    Result.all(
      (for {
        (text, name) <- List(
                          "\"unitPrice\""       -> "unitPrice",
                          "\"unit\\u0050rice\"" -> "unitPrice",
                          "\"한글\""              -> "한글",
                          "\"a b\""             -> "a b",
                          "\"\""                -> "",
                          "\"\\\"\""            -> "\"",
                        )
        rules        <- bothRules
      } yield both(text, rules, name)) ++
        List(
          "'unitPrice'"     -> "unitPrice",
          "'unit\\x50rice'" -> "unitPrice",
          "''"              -> "",
          "unitPrice"       -> "unitPrice",
          "unit\\u0050rice" -> "unitPrice",
          "\\u0075nitPrice" -> "unitPrice",
          "$"               -> "$",
          "_1"              -> "_1",
          "한글"              -> "한글",
          "\\ud55c글"        -> "한글",
          "été"             -> "été",
          "null"            -> "null",
          "true"            -> "true",
          "Infinity"        -> "Infinity",
          "a\u200d\u200cb"  -> "a\u200d\u200cb",
        ).map { case (text, name) => both(text, Rules.json5, name) } ++
        List("'a'", "a", "\\u0061", "한", "1", "").map(text =>
          readKey(document(text), Rules.json) ==== Left(Failure(1, "expected a key"))
        ) ++
        List("'a'", "a", "\\u0061", "").map(text =>
          lookUp(document(text), Rules.json, "a", "") ==== Left(Failure(1, "expected a key"))
        ) ++
        List("1", "1a", "-a", ".", "", "€", "\u0301a", "\u200da", "😀", "[", "\u0000").map(text =>
          readKey(document(text), Rules.json5) ==== Left(Failure(1, "expected a key"))
        )
    )

  private def both(text: String, rules: Rules, name: String): Result = {
    val input = document(text)
    val end   = input.length - 2
    Result
      .all(
        List(
          readKey(input, rules) ==== Right((name, end)),
          lookUp(input, rules, "x", name, "y") ==== Right((1, end)),
          lookUp(input, rules, "x", s"${name}a", s"a$name") ==== Right((-1, end)),
        )
      )
      .log(text)
  }

  def testLengths: Result =
    Result.all(
      for {
        length <- List.range(0, 41)
        name   = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNO".take(length)
        others = name.indices.map(i => name.updated(i, '_')).toList
        text <- List(s"\"$name\"", s"'$name'") ++ (if (name.isEmpty) Nil else List(name))
      } yield Result
        .all(
          List(
            lookUp(document(text), Rules.json5, (others ++ List(name))*).map(_._1) ==== Right(length),
            lookUp(document(text), Rules.json5, (others ++ List(s"${name}a", name.drop(1) + "?"))*)
              .map(_._1) ==== Right(-1),
          )
        )
        .log(text)
    )

  /** The raw bytes of these keys are equal to the declared name, but JSON5 needs quotes for it. */
  def testNotIdentifiers: Result =
    Result.all(
      List(
        lookUp(document("€"), Rules.json5, "€") ==== Left(Failure(1, "expected a key")),
        lookUp(document("a€"), Rules.json5, "a€") ==== Left(Failure(2, "expected :")),
        lookUp(document("a\\b"), Rules.json5, "a\\b") ==== Left(Failure(3, "expected u after \\")),
        lookUp(document("1a"), Rules.json5, "1a") ==== Left(Failure(1, "expected a key")),
        lookUp(document("a-b"), Rules.json5, "a-b") ==== Left(Failure(2, "expected :")),
        lookUp(document("𐐀"), Rules.json5, "𐐀") ==== Left(Failure(1, "expected a key")),
        lookUp(document("\"€\""), Rules.json5, "€").map(_._1) ==== Right(0),
        lookUp(document("'a\\\\b'"), Rules.json5, "a\\b").map(_._1) ==== Right(0),
      )
    )

  def testHalfPair: Result =
    Result.all(
      List(
        lookUp(document("\"?\""), Rules.json, "\ud800").map(_._1) ==== Right(-1),
        lookUp(document("\"\\ud800\""), Rules.json, "?", "\ud800").map(_._1) ==== Right(1),
        lookUp(document("\"\\ud800\""), Rules.json, "\udc00", "?").map(_._1) ==== Right(-1),
      )
    )

  def testNoNames: Result =
    Result.all(
      List("\"\"", "a", "'a'", "\"abcdefghi\"").map(text =>
        lookUp(document(text), Rules.json5).map(_._1) ==== Right(-1)
      )
    )

  def testMany: Result = {
    val names = List.tabulate(300)(i => s"field${i.toString}")
    names.zipWithIndex.map {
      case (name, i) => lookUp(document(name), Rules.json5, names*).map(_._1) ==== Right(i)
    } match {
      case results => Result.all(results)
    }
  }

  /** Compares with the table. A character that ends the name can only be white space or a comment here. */
  def testCharacters: Result = {
    val spaces = SimpleDocumentReader.SpaceOfJson5.toSet ++ " \n\r\t".toSet
    val wrong  = for {
      c <- (1 to 0xffff).map(_.toChar)
      if !Character.isSurrogate(c) && c != '\\' && c != '/' && c != ':' && c != '"' && c != '\'' && c != '}'
      first          = readKey(document(c.toString), Rules.json5)
      second         = readKey(document(s"a$c"), Rules.json5)
      width          = c.toString.getBytes(UTF_8).length
      expectedFirst  = if (NameCharacters.isStart(c)) Right((c.toString, 2 + width))
                       else if (spaces(c)) Left(Failure(1 + width, "expected a key"))
                       else Left(Failure(1, "expected a key"))
      expectedSecond = if (NameCharacters.isPart(c)) Right((s"a$c", 3 + width))
                       else if (spaces(c)) Right(("a", 3 + width))
                       else Left(Failure(2, "expected :"))
      if first != expectedFirst || second != expectedSecond
    } yield (c.toInt, first, second)
    wrong.take(5).toList ==== Nil
  }

  def testEscapes: Result = {
    val message = "expected an escape for a character of a name"
    val wrong   = for {
      c <- (0 to 0xffff).map(_.toChar)
      escape = "\\u%04x".format(c.toInt)
      first  = readKey(document(escape), Rules.json5)
      second = readKey(document(s"a$escape"), Rules.json5)
      if first != (if (NameCharacters.isStart(c)) Right((c.toString, 8)) else Left(Failure(1, message))) ||
        second != (if (NameCharacters.isPart(c)) Right((s"a$c", 9)) else Left(Failure(2, message)))
    } yield (c.toInt, first, second)
    wrong.take(5).toList ==== Nil
  }

  def testMalformed: Result = {
    def bytes(text: String) = readKey(text.getBytes(ISO_8859_1), Rules.json5)
    Result.all(
      List(
        bytes("{a\u00ff:1}") ==== Left(Failure(2, "expected valid UTF-8")),
        bytes("{\u0080:1}") ==== Left(Failure(1, "expected valid UTF-8")),
        bytes("{a\u00ed\u0095:1}") ==== Left(Failure(2, "expected valid UTF-8")),
        bytes("{a\u00ed\u00a0\u0080:1}") ==== Left(Failure(2, "expected valid UTF-8")),
        bytes("{a\u00f0\u0090:1}") ==== Left(Failure(2, "expected valid UTF-8")),
        bytes("{a\u00c3") ==== Left(Failure(2, "expected valid UTF-8")),
        bytes("{a") ==== Left(Failure(2, "expected :")),
        bytes("{a\\") ==== Left(Failure(3, "expected u after \\")),
        bytes("{a\\u00") ==== Left(Failure(6, "expected a hexadecimal digit")),
        bytes("{a\\u00g1:1}") ==== Left(Failure(6, "expected a hexadecimal digit")),
        bytes("{a\\x61:1}") ==== Left(Failure(3, "expected u after \\")),
      )
    )
  }

  def testSpace: Result =
    Result.all(
      for {
        space <-
          SimpleDocumentReader.SpaceOfJson5.map(_.toString) ++ List(" ", "\t", "\n", "\r", "/**/", "//\n", "//\u2028")
        text  <- List("a", "\"a\"", "'a'", "\\u0061")
      } yield Result.all(
        List(
          (lookUp(document(s"$space$text$space"), Rules.json5, "a").map(_._1) ==== Right(0))
            .log(s"${space.head.toInt} $text"),
          readKey(document(s"$space$text$space"), Rules.json5).map(_._1) ==== Right("a"),
        )
      )
    )

  /** The buffer for the characters must grow. */
  def testLongName: Result =
    Result.all(
      List("a" * 5000, "é" * 5000, "한" * 5000, "\\u0061" * 5000).map { text =>
        val name = text.replace("\\u0061", "a")
        readKey(document(text), Rules.json5).map(_._1) ==== Right(name)
      }
    )

  def testPropertyNames: Result =
    Result.all(
      List("__proto__", "constructor", "toString", "hasOwnProperty", "length").map { name =>
        val input = document(s"\"$name\"")
        lookUp(input, Rules.json, "a", name)
          .map(_._1)
          .====(Right(1))
          .and(lookUp(input, Rules.json, "a", "b").map(_._1) ==== Right(-1))
      }
    )

}
