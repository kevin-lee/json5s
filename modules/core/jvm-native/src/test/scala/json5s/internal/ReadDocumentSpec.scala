package json5s.internal

import hedgehog.*
import hedgehog.runner.*
import json5s.MaxDepth
import json5s.internal.SimpleReader.Failure

import java.nio.charset.StandardCharsets.{ISO_8859_1, UTF_8}

/** Reads and skips whole documents. */
object ReadDocumentSpec extends Properties {

  private val bothRules: List[Rules] = List(Rules.json, Rules.json5)

  private val NotUtf8 = "expected valid UTF-8"

  override def tests: List[Test] = List(
    property("documents of JSON", testDocuments(Rules.json)),
    property("documents of JSON5", testDocuments(Rules.json5)),
    property("documents of JSON that are almost valid", testAlmost(Rules.json)).withTests(1000),
    property("documents of JSON5 that are almost valid", testAlmost(Rules.json5)).withTests(1000),
    property("a document that stops at every place", testStops),
    property("values one after the other, in a part of an array", testParts),
    example("every text of up to 4 characters", testShortTexts),
    example("each byte after a value", testNextByte),
    example("a separator is missing, twice there or the wrong one", testSeparators),
    example("only JSON5 has a comma after the last item", testTrailingComma),
    example("true, false and null", testWords),
    example("skipping accepts what reading accepts, for each kind of value", testSkipExamples),
    property("skipping accepts malformed UTF-8 in quotes", testSkipMalformed),
    example("the scans for skipped strings stop at the first special byte, at every place", testScans),
    property("random bytes", testRandomBytes),
    example("the limit for open objects and arrays", testLimit),
    example("closed objects and arrays do not count", testClosed),
    example("100,000 open arrays or objects", testVeryDeep),
    example("a skipped value needs no stack", testDeepSkip),
    example("a reader works after a failure", testReuse),
  )

  private def load(reader: Reader, input: Array[Byte], from: Int, until: Int, rules: Rules, limit: Int): Unit =
    reader.load(input, from, until, rules, MaxDepth(limit))

  private def attempt[A](run: => A): Either[Failure, A] =
    try Right(run)
    catch {
      case failure: ReadFailure => Left(Failure(failure.position, failure.getMessage))
    }

  private def read(input: Array[Byte], rules: Rules, limit: Int): Either[Failure, Tree] = {
    val reader = new Reader
    load(reader, input, 0, input.length, rules, limit)
    attempt {
      reader.skipSpace()
      val tree = Tree.read(reader, rules)
      reader.readEnd()
      tree
    }
  }

  private def skip(input: Array[Byte], rules: Rules, limit: Int): Either[Failure, Unit] = {
    val reader = new Reader
    load(reader, input, 0, input.length, rules, limit)
    attempt {
      reader.skipSpace()
      reader.skipValue()
      reader.readEnd()
    }
  }

  private def show(input: Array[Byte]): String = s"${new String(input, UTF_8)} (${input.map(_ & 0xff).mkString(" ")})"

  /** Compares reading and skipping with the simple reader, also the place and the message of the failure. When reading
    * stops at malformed UTF-8, skipping can only go on.
    */
  private def check(input: Array[Byte], rules: Rules, limit: Int = 128): Result = {
    val expected = SimpleDocumentReader.read(input, 0, input.length, rules, limit)
    val skipped  = skip(input, rules, limit)
    val sameSkip = expected match {
      case Left(Failure(position, NotUtf8)) => Result.assert(skipped.fold(_.position >= position, _ => true))
      case _ => skipped ==== expected.map(_ => ())
    }
    (read(input, rules, limit) ==== expected)
      .log("read")
      .and(sameSkip.log("skip"))
      .log(s"${rules.toString}: ${show(input)}")
  }

  private def check(text: String, rules: Rules): Result = check(text.getBytes(UTF_8), rules)

  /** Checks many inputs and returns the first difference. */
  private def firstDifference(cases: Iterator[(Array[Byte], Rules)]): Result =
    cases.map { case (input, rules) => check(input, rules) }.find(!_.success).getOrElse(Result.success)

  private def accepts(text: String, rules: Rules, tree: Tree): Result =
    check(text, rules).and(read(text.getBytes(UTF_8), rules, 128) ==== Right(tree))

  private def rejects(text: String, rules: Rules, position: Int, message: String): Result = {
    val input = text.getBytes(UTF_8)
    check(text, rules).and(read(input, rules, 128) ==== Left(Failure(position, message)))
  }

  private def testDocuments(rules: Rules): Property =
    for {
      document <- DocumentGens.document(rules).log("document")
    } yield Result.all(
      // a document of JSON means the same in JSON5
      (if (rules == Rules.json) bothRules else List(rules)).map(accepts(document.text, _, document.tree))
    )

  private def testAlmost(rules: Rules): Property =
    for {
      input <- DocumentGens.almost(rules).log("input")
    } yield Result.all(bothRules.map(check(input, _)))

  def testStops: Property =
    for {
      document <- DocumentGens.document(Rules.json5).log("document")
    } yield {
      val input = document.text.getBytes(UTF_8)
      firstDifference(Iterator.range(0, Math.min(input.length, 300)).map(length => (input.take(length), Rules.json5)))
    }

  /** The bytes around the part would change the result of a reader that looks too far. */
  def testParts: Property =
    for {
      rules     <- StringGens.rules.log("rules")
      documents <- DocumentGens.document(rules).list(Range.linear(1, 5)).log("documents")
      before    <- Gen.element1("", "1", "\"", "[[", "// ").log("before")
      after     <- Gen.element1("", "1", "\"", "]", "}", " */", ",1").log("after")
    } yield {
      val reader = new Reader
      Result.all(
        documents.map { document =>
          val input = (before + document.text + after).getBytes(UTF_8)
          val from  = before.length
          val until = input.length - after.length
          load(reader, input, from, until, rules, 128)
          reader.skipSpace()
          val tree  = Tree.read(reader, rules)
          reader.readEnd()
          val end   = reader.position
          load(reader, input, from, until, rules, 128)
          reader.skipSpace()
          reader.skipValue()
          reader.readEnd()
          Result.all(List(tree ==== document.tree, end ==== until, reader.position ==== until))
        }
      )
    }

  def testShortTexts: Result = {
    val pieces = List("{", "}", "[", "]", ",", ":", "\"", "'", "a", "1", "/", "*", " ", "\n", "\\")
    def texts(length: Int): Iterator[String] =
      if (length == 0) Iterator.single("") else texts(length - 1).flatMap(text => pieces.iterator.map(text + _))
    firstDifference(
      for {
        length <- Iterator.range(0, 5)
        text   <- texts(length)
        rules  <- bothRules.iterator
      } yield (text.getBytes(UTF_8), rules)
    )
  }

  /** 0 looks like the byte after the end of the input, and -1 must not mean the end either. */
  def testNextByte: Result =
    firstDifference(
      for {
        text  <- List(
                   "1",
                   "[1",
                   "[1,",
                   "[",
                   "{",
                   "{\"a\"",
                   "{\"a\":",
                   "{a",
                   "{a:",
                   "{\"a\":1",
                   "{\"a\":1,",
                   "true",
                   ""
                 ).iterator
        byte  <- Iterator.range(0, 256)
        rest  <- List("", "]", "}", "1}", ":1}").iterator
        rules <- bothRules.iterator
      } yield (text.getBytes(ISO_8859_1) ++ Array(byte.toByte) ++ rest.getBytes(ISO_8859_1), rules)
    )

  def testSeparators: Result =
    Result.all(
      bothRules.flatMap { rules =>
        List(
          rejects("[1 2]", rules, 3, "expected , or ]"),
          rejects("[1,,2]", rules, 3, "expected a value"),
          rejects("[,1]", rules, 1, "expected a value"),
          rejects("[,]", rules, 1, "expected a value"),
          rejects("[1}", rules, 2, "expected , or ]"),
          rejects("[1:2]", rules, 2, "expected , or ]"),
          rejects("{\"a\":1 \"b\":2}", rules, 7, "expected , or }"),
          rejects("{\"a\":1,,\"b\":2}", rules, 7, "expected a key"),
          rejects("{,}", rules, 1, "expected a key"),
          rejects("{\"a\" 1}", rules, 5, "expected :"),
          rejects("{\"a\"}", rules, 4, "expected :"),
          rejects("{\"a\":}", rules, 5, "expected a value"),
          rejects("{\"a\"::1}", rules, 5, "expected a value"),
          rejects("{\"a\":1]", rules, 6, "expected , or }"),
          rejects("[1.2.3]", rules, 4, "expected , or ]"),
          rejects("[1", rules, 2, "expected , or ]"),
          rejects("{\"a\":1", rules, 6, "expected , or }"),
          rejects("[", rules, 1, "expected a value"),
          rejects("{", rules, 1, "expected a key"),
          rejects("", rules, 0, "expected a value"),
          rejects("1 2", rules, 2, "expected the end of the input"),
          rejects("[] ]", rules, 3, "expected the end of the input"),
        )
      } ++ List(
        rejects("[1 /* */]", Rules.json, 3, "expected , or ]"),
        rejects("{a:1}", Rules.json, 1, "expected a key"),
        rejects("{'a':1}", Rules.json, 1, "expected a key"),
        rejects("['a']", Rules.json, 1, "expected a value"),
      )
    )

  def testTrailingComma: Result = {
    val one = Tree.number(1)
    Result.all(
      List(
        accepts("[1,]", Rules.json5, Tree.Arr(List(one))),
        accepts("[1 , /* , */ ]", Rules.json5, Tree.Arr(List(one))),
        accepts("{a:1,}", Rules.json5, Tree.Obj(List("a" -> one))),
        accepts("{a:1 ,\n}", Rules.json5, Tree.Obj(List("a" -> one))),
        rejects("[1,]", Rules.json, 3, "expected a value"),
        rejects("{\"a\":1, }", Rules.json, 8, "expected a key"),
        rejects("[1,,]", Rules.json5, 3, "expected a value"),
        rejects("{a:1,,}", Rules.json5, 5, "expected a key"),
      )
    )
  }

  def testWords: Result =
    Result.all(
      List("true" -> Tree.Bool(true), "false" -> Tree.Bool(false), "null" -> Tree.Null).flatMap {
        case (word, tree) =>
          accepts(word, Rules.json, tree) ::
            List.range(1, word.length).map(i => rejects(word.take(i), Rules.json, i, s"expected $word")) ++
            word.indices.drop(1).map(i => rejects(word.updated(i, 'x'), Rules.json5, i, s"expected $word"))
      } ++ List(
        attempt(loaded("1").readBoolean()) ==== Left(Failure(0, "expected true or false")),
        loaded("1").readNull() ==== false,
        attempt(loaded("nul1").readNull()) ==== Left(Failure(3, "expected null")),
        attempt(loaded("1").openObject()) ==== Left(Failure(0, "expected an object")),
        attempt(loaded("1").openArray()) ==== Left(Failure(0, "expected an array")),
      )
    )

  private def loaded(text: String): Reader = {
    val reader = new Reader
    val input  = text.getBytes(UTF_8)
    load(reader, input, 0, input.length, Rules.json, 128)
    reader
  }

  private val values: List[String] = List(
    "\"a\\\r\nb\"",
    "\"a\\\rb\"",
    "\"a\\\nb\"",
    "'a\\\r\nb'",
    "\"\\\u2028\"",
    "\"\\한\"",
    "\"\\0\"",
    "\"\\01\"",
    "\"\\1\"",
    "\"\\x4\"",
    "\"\\x41\"",
    "\"\\u12G4\"",
    "\"\\ud800\"",
    "\"\\v\"",
    "\"\\'\"",
    "'\\\"'",
    "'\"'",
    "\"'\"",
    "\"\t\"",
    "\"\n\"",
    "'\r'",
    "\"\u0000\"",
    "\"",
    "'",
    "\"\\",
    "\"\\\"",
    "'\\'",
    "0",
    "-0",
    "00",
    "01",
    "-",
    "-x",
    "+1",
    "+",
    "-+1",
    ".5",
    ".",
    "-.",
    "5.",
    "5.e1",
    ".e1",
    "1e",
    "1e+",
    "1E-5",
    "1e5.5",
    "0x",
    "0xG",
    "0xAf",
    "-0X1",
    "1x1",
    "00x1",
    "Infinity",
    "-Infinity",
    "+NaN",
    "Inf",
    "NaNa",
    "infinity",
    "1" * 100,
    "0." + "0" * 100,
    s"1.${"9" * 20}e-${"0" * 20}1",
    "1" * 20 + "x",
    "1e" + "9" * 30,
    "TRUE",
    "nulll",
    "{a:1}",
    "[1]",
  )

  def testSkipExamples: Result =
    Result.all(
      for {
        value <- values
        text  <- List(value, s"[$value]", s"[$value,1]", s"{\"a\":$value}", s"{\"a\":$value,\"b\":[]}")
        rules <- bothRules
      } yield check(text, rules)
    )

  /** The same document with other bytes in place of each `#`. */
  def testSkipMalformed: Property =
    for {
      bad    <- Gen.int(Range.constant(0x80, 0xff)).list(Range.linear(1, 12)).log("bad")
      before <- Gen.int(Range.linear(0, 20)).log("before")
    } yield {
      val quoted = s"${"a" * before}#\\n#"
      val text   = s"""[{"$quoted":'$quoted','$quoted':"$quoted","b":"\\#"}] /*$quoted*/ //$quoted"""
      val input  = text
        .split("#", -1)
        .toList
        .map(_.getBytes(UTF_8))
        .reduceLeft((left, right) => left ++ bad.map(_.toByte) ++ right)
      skip(input, Rules.json5, 128) ==== Right(())
    }

  /** A scan that stops too early does not change the result, but it makes the reader slow. So this test needs the place. */
  def testScans: Result =
    Result.all(
      for {
        from    <- List.range(0, 9)
        length  <- List.range(0, 71)
        special <- List('"', '\'', '\\', '\n').map(_.toInt)
        others  <- List(List('a'.toInt, 0x80), List('a'.toInt, 0xff))
      } yield {
        val before = Array.fill[Byte](from)('"') ++ Array.tabulate(length)(i => others(i % 2).toByte)
        val input  = before ++ Array.fill[Byte](40)(special.toByte)
        def end(scan: (Array[Byte], Int) => Int, stops: Boolean) =
          if (stops) (scan(input, from) ==== from + length).log(s"$from $length $special") else Result.success
        end(Reader.endOfDoubleQuotes, special != '\'').and(end(Reader.endOfSingleQuotes, special != '"'))
      }
    )

  def testRandomBytes: Property =
    for {
      bytes <- Gen.byte(Range.constant(Byte.MinValue, Byte.MaxValue)).list(Range.linear(0, 60)).log("bytes")
      open  <- Gen.element1("", "[", "{", "[\"", "{a:", "/*", "//").log("open")
      rules <- StringGens.rules.log("rules")
    } yield check(open.getBytes(UTF_8) ++ bytes, rules)

  /** `count` open objects and arrays with a value inside. `isObject` selects the kind of each level. */
  private def nested(count: Int, isObject: Int => Boolean): String = {
    val kinds = List.range(0, count).map(isObject)
    kinds.map(if (_) "{\"a\":" else "[").mkString + "1" + kinds.reverse.map(if (_) "}" else "]").mkString
  }

  private val kinds: List[Int => Boolean] = List(_ => false, _ => true, _ % 2 == 0, _ % 3 == 0, i => (i >> 3) % 2 == 0)

  def testLimit: Result =
    Result.all(
      for {
        limit <- List(1, 2, 63, 64, 65, 127, 128, 129, 200)
        kind  <- kinds
        rules <- bothRules
        exact   = nested(limit, kind).getBytes(UTF_8)
        tooDeep = nested(limit + 1, kind).getBytes(UTF_8)
        place   = nested(limit, kind).indexOf("1")
        failure = Left(Failure(place, s"expected at most ${limit.toString} open objects and arrays"))
      } yield Result
        .all(
          List(
            Result.assert(read(exact, rules, limit).isRight),
            skip(exact, rules, limit) ==== Right(()),
            read(tooDeep, rules, limit) ==== failure,
            skip(tooDeep, rules, limit) ==== failure,
            check(exact, rules, limit),
            check(tooDeep, rules, limit),
            // a skipped value inside open arrays counts them too
            skipInside(limit, limit, kind) ==== Right(()),
            skipInside(limit + 1, limit, kind).left.map(_.message) ==== failure.left.map(_.message),
            // an empty one counts too
            skip(("[" * limit + "{}" + "]" * limit).getBytes(UTF_8), rules, limit) ====
              Left(Failure(limit, s"expected at most ${limit.toString} open objects and arrays")),
          )
        )
        .log(s"$limit")
    )

  /** Opens half of the levels with the read methods and skips the rest. */
  private def skipInside(levels: Int, limit: Int, isObject: Int => Boolean): Either[Failure, Unit] = {
    val reader = new Reader
    val input  = nested(levels, isObject).getBytes(UTF_8)
    load(reader, input, 0, input.length, Rules.json, limit)
    attempt {
      val outer = levels / 2
      List.range(0, outer).foreach { i =>
        if (isObject(i)) {
          val _ = reader.openObject()
          val _ = reader.readKey()
        } else { val _ = reader.openArray() }
      }
      reader.skipValue()
      List.range(0, outer).reverse.foreach { i =>
        val more = if (isObject(i)) reader.nextField() else reader.nextElement()
        if (more) throw new ReadFailure(reader.position, "one more")
      }
      reader.readEnd()
    }
  }

  def testClosed: Result = {
    val inner = List("[]", "{}", "[1]", "{\"a\":1}", "[[],[1]]", "{\"a\":{},\"b\":[]}")
    val many  = List.fill(100)(inner).flatten.mkString("[", ",", "]").getBytes(UTF_8)
    val comma = "[[1,],{a:1,},[1,],{a:1,},[[1,],],]".getBytes(UTF_8)
    Result.all(
      List(
        Result.assert(read(many, Rules.json, 3).isRight),
        skip(many, Rules.json, 3) ==== Right(()),
        Result.assert(read(many, Rules.json, 2).isLeft),
        Result.assert(skip(many, Rules.json, 2).isLeft),
        Result.assert(read(comma, Rules.json5, 3).isRight),
        skip(comma, Rules.json5, 3) ==== Right(()),
      )
    )
  }

  def testVeryDeep: Result =
    Result.all(
      for {
        text  <- List("[" * 100000, "{\"a\":" * 100000, "[{\"a\":" * 50000, "[" * 100000 + "]" * 100000)
        rules <- bothRules
        input   = text.getBytes(UTF_8)
        failure = "expected at most 128 open objects and arrays"
      } yield Result.all(
        List(
          read(input, rules, 128).left.map(_.message) ==== Left(failure),
          skip(input, rules, 128).left.map(_.message) ==== Left(failure),
        )
      )
    )

  def testDeepSkip: Result =
    Result.all(
      kinds.map { kind =>
        val input = nested(300000, kind).getBytes(UTF_8)
        skip(input, Rules.json, 300000)
          .====(Right(()))
          .and(skip(input.dropRight(1), Rules.json, 300000).left.map(_.position) ==== Left(input.length - 1))
          .and(skip(input, Rules.json, 299999).isLeft ==== true)
      }
    )

  def testReuse: Result = {
    val reader = new Reader
    val deep   = ("[" * 128).getBytes(UTF_8)
    val full   = nested(128, _ => false).getBytes(UTF_8)
    Result.all(
      List.range(0, 3).flatMap { _ =>
        load(reader, deep, 0, deep.length, Rules.json, 128)
        val broken = attempt(reader.skipValue())
        load(reader, deep, 0, deep.length, Rules.json, 128)
        val open   = attempt(Tree.read(reader, Rules.json))
        load(reader, full, 0, full.length, Rules.json, 128)
        val read   = attempt(Tree.read(reader, Rules.json))
        load(reader, full, 0, full.length, Rules.json, 1)
        val lower  = attempt(Tree.read(reader, Rules.json))
        List(
          broken ==== Left(Failure(128, "expected a value")),
          open ==== Left(Failure(128, "expected a value")),
          Result.assert(read.isRight),
          lower ==== Left(Failure(1, "expected at most 1 open objects and arrays")),
        )
      }
    )
  }

}
