//> using dep org.scalameta::munit:1.3.6

import java.io.{ByteArrayInputStream, ByteArrayOutputStream, PrintStream}
import java.lang.reflect.{InvocationHandler, Method, Proxy}
import java.nio.charset.StandardCharsets
import java.util.Random
import javax.sound.midi.{MidiChannel, Synthesizer}
import scala.collection.mutable.ArrayBuffer

class RegressionSuite extends munit.FunSuite:
  private def withConsoleInput[A](input: String)(body: => A): (A, String) =
    val output = new ByteArrayOutputStream()
    val stream = new PrintStream(output, true, StandardCharsets.UTF_8)
    val result = scala.Console.withIn(new ByteArrayInputStream(input.getBytes(StandardCharsets.UTF_8))) {
      scala.Console.withOut(stream)(body)
    }
    (result, output.toString(StandardCharsets.UTF_8))

  test("every listed chord type can be looked up by its suffix"):
    ChordType.chordTypes.foreach { chordType =>
      assertEquals(ChordType.fromString(chordType.suffix), Some(chordType))
    }
    assertEquals(ChordType.fromString("unknown"), None)

  test("interval spelling preserves pitch across every root and chord tone"):
    Notes.allRoots.foreach { root =>
      ChordType.chordTypes.foreach { chordType =>
        chordType.tones.foreach { tone =>
          val spelled = Notes.spellInterval(root, tone.semitones, tone.diatonicDegree)
          val expectedPitch = (Notes.enharmonicIndex(root) + tone.semitones) % 12
          assertEquals(Notes.enharmonicIndex(spelled), expectedPitch, s"$root ${chordType.suffix} ${tone.role}")
        }
      }
    }

  test("interval spelling uses the expected diatonic note names"):
    assertEquals(Notes.spellInterval("C#", 4, 3), "E#")
    assertEquals(Notes.spellInterval("Db", 4, 3), "F")
    assertEquals(Notes.spellInterval("C", 14, 9), "D")
    assertEquals(Notes.spellInterval("Bb", 10, 7), "Ab")

  test("enharmonic matching accepts alternate spellings but rejects different pitches"):
    assert(Notes.notesAreEnharmonic("Db", "C#"))
    assert(Notes.notesAreEnharmonic("B#", "C"))
    assert(!Notes.notesAreEnharmonic("C", "C#"))

  test("quiz answer normalization handles whitespace, case, and Unicode accidentals"):
    assertEquals(normalize("  D♭  "), "db")
    assert(notesMatch("  D♭  ", "C#"))
    assert(notesMatch(" c# ", "C♯"))
    assert(notesMatch("D♯", "Eb"))
    assert(!notesMatch("D", "C#"))

  test("difficulty filters contain the intended chord types"):
    assertEquals(filteredChordTypes(1).map(_.suffix), List("maj", "m", "7", "maj7", "m7"))
    assertEquals(
      filteredChordTypes(2).map(_.suffix),
      List("maj", "m", "7", "maj7", "m7", "dim", "aug", "sus2", "sus4", "9", "6", "m6")
    )
    assertEquals(filteredChordTypes(3), ChordType.chordTypes)
    assertEquals(filteredChordTypes(0), ChordType.chordTypes)

  test("quiz score percentage handles empty and populated scores"):
    assertEquals(QuizStats().pct, 0)
    assertEquals(QuizStats(correct = 2, total = 3).pct, 66)
    assertEquals(QuizStats(correct = 3, total = 3).summary, "3/3 (100%)")

  test("random selections stay within their pools and mixed mode selects each quiz mode"):
    val random = new Random(2026)
    (1 to 100).foreach { _ =>
      assert(Notes.allRoots.contains(randomRoot(random)))
      (1 to 3).foreach { level =>
        assert(filteredChordTypes(level).contains(randomChordType(level, random)))
      }
    }

    val mixedModes = (1 to 100).map(_ => randomQuestionMode(4, random)).toSet
    assertEquals(mixedModes, Set(1, 2, 3))
    assertEquals(randomQuestionMode(2, random), 2)

  test("game loop accepts correct answers in each quiz mode and reports the score"):
    (1 to 3).foreach { mode =>
      val seed = 1200 + mode
      val expectedRandom = new Random(seed)
      val root = randomRoot(expectedRandom)
      val chordType = randomChordType(3, expectedRandom)
      val answers = mode match
        case 1 => notesFor(root, chordType).map(_._2)
        case 2 => List(notesFor(root, chordType)(expectedRandom.nextInt(chordType.tones.size))._2)
        case 3 => List(root + chordType.suffix)

      val (_, output) = withConsoleInput((answers :+ "stats" :+ "q").mkString("\n")) {
        gameLoop(mode, 3, new Random(seed))
      }

      assert(output.contains("Score so far: 1/1 (100%)"), s"mode $mode did not record a correct answer")
      assert(output.contains("1/1 (100%)"), s"mode $mode did not report the score")
    }

  test("game loop skips a question without counting it"):
    val (_, output) = withConsoleInput("skip\nq\n") {
      gameLoop(1, 3, new Random(44))
    }
    assert(output.contains("Question skipped"))
    assert(output.contains("0/0 (0%)"))

  test("play commands replay the chord and continue reading the answer"):
    val chordType = ChordType.fromString("maj").get
    val played = ArrayBuffer.empty[(String, ChordType)]
    val (answer, _) = withConsoleInput("play\nplay\nC#\n") {
      skipRead("C", chordType, (root, chord) => played += root -> chord)
    }

    assertEquals(answer, "c#")
    assertEquals(played.toList, List(("C", chordType), ("C", chordType)))

  test("skip command throws the quiz skip signal"):
    val chordType = ChordType.fromString("maj").get
    val error = intercept[Skip] {
      withConsoleInput("skip\n") {
        skipRead("C", chordType, (_, _) => ())
      }
    }
    assertEquals(error.getMessage, "Question skipped")

  test("MIDI playback sends chord pitches, releases them, and closes the synthesizer"):
    val events = ArrayBuffer.empty[String]
    val lifecycle = ArrayBuffer.empty[String]
    val pauses = ArrayBuffer.empty[Long]

    val channel = Proxy.newProxyInstance(
      classOf[MidiChannel].getClassLoader,
      Array(classOf[MidiChannel]),
      new InvocationHandler:
        override def invoke(proxy: Object, method: Method, args: Array[Object]): Object =
          method.getName match
            case "noteOn" =>
              events += s"on:${args(0)}:${args(1)}"
              null
            case "noteOff" =>
              events += s"off:${args(0)}"
              null
            case other => fail(s"Unexpected MIDI channel call: $other")
    ).asInstanceOf[MidiChannel]

    val synthesizer = Proxy.newProxyInstance(
      classOf[Synthesizer].getClassLoader,
      Array(classOf[Synthesizer]),
      new InvocationHandler:
        override def invoke(proxy: Object, method: Method, args: Array[Object]): Object =
          method.getName match
            case "open" =>
              lifecycle += "open"
              null
            case "getChannels" => Array(channel)
            case "close" =>
              lifecycle += "close"
              null
            case other => fail(s"Unexpected synthesizer call: $other")
    ).asInstanceOf[Synthesizer]

    Synth.playChord("C", ChordType.fromString("maj").get, synthesizer, millis => pauses += millis)

    assertEquals(events.toList, List("on:60:80", "on:64:80", "on:67:80", "off:60", "off:64", "off:67"))
    assertEquals(lifecycle.toList, List("open", "close"))
    assertEquals(pauses.toList, List(1200L))
