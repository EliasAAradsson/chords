//> using dep org.scalameta::munit:1.3.6

class RegressionSuite extends munit.FunSuite:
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
