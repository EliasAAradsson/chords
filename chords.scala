import scala.io.StdIn
import scala.util.Random

object ChordQuiz {

  // ── Music theory primitives ───────────────────────────────────────────────

  val chromaticSharp = Vector("C","C#","D","D#","E","F","F#","G","G#","A","A#","B")
  val chromaticFlat  = Vector("C","Db","D","Eb","E","F","Gb","G","Ab","A","Bb","B")

  /** Prefer flats for these roots */
  val flatRoots = Set("F","Bb","Eb","Ab","Db","Gb")

  def enharmonicIndex(note: String): Int = {
    val idx = chromaticSharp.indexOf(note)
    if (idx >= 0) idx else chromaticFlat.indexOf(note)
  }

  def noteAt(root: String, semitones: Int): String = {
    val idx = (enharmonicIndex(root) + semitones) % 12
    if (flatRoots.contains(root)) chromaticFlat(idx) else chromaticSharp(idx)
  }

  // ── Chord role descriptors ────────────────────────────────────────────────

  case class ChordTone(role: String, semitones: Int)

  // ── Chord type definitions ────────────────────────────────────────────────

  case class ChordType(
    suffix: String,
    description: String,
    tones: List[ChordTone]
  )

  val chordTypes: List[ChordType] = List(
    ChordType("maj", "Major", List(
      ChordTone("Root",        0),
      ChordTone("Major 3rd",   4),
      ChordTone("Perfect 5th", 7)
    )),
    ChordType("m", "Minor", List(
      ChordTone("Root",        0),
      ChordTone("Minor 3rd",   3),
      ChordTone("Perfect 5th", 7)
    )),
    ChordType("7", "Dominant 7th", List(
      ChordTone("Root",        0),
      ChordTone("Major 3rd",   4),
      ChordTone("Perfect 5th", 7),
      ChordTone("Minor 7th",   10)
    )),
    ChordType("maj7", "Major 7th", List(
      ChordTone("Root",        0),
      ChordTone("Major 3rd",   4),
      ChordTone("Perfect 5th", 7),
      ChordTone("Major 7th",   11)
    )),
    ChordType("m7", "Minor 7th", List(
      ChordTone("Root",        0),
      ChordTone("Minor 3rd",   3),
      ChordTone("Perfect 5th", 7),
      ChordTone("Minor 7th",   10)
    )),
    ChordType("dim", "Diminished", List(
      ChordTone("Root",           0),
      ChordTone("Minor 3rd",      3),
      ChordTone("Diminished 5th", 6)
    )),
    ChordType("dim7", "Diminished 7th", List(
      ChordTone("Root",              0),
      ChordTone("Minor 3rd",         3),
      ChordTone("Diminished 5th",    6),
      ChordTone("Diminished 7th",    9)
    )),
    ChordType("m7b5", "Half-Diminished (m7♭5)", List(
      ChordTone("Root",           0),
      ChordTone("Minor 3rd",      3),
      ChordTone("Diminished 5th", 6),
      ChordTone("Minor 7th",      10)
    )),
    ChordType("aug", "Augmented", List(
      ChordTone("Root",           0),
      ChordTone("Major 3rd",      4),
      ChordTone("Augmented 5th",  8)
    )),
    ChordType("sus2", "Suspended 2nd", List(
      ChordTone("Root",        0),
      ChordTone("Major 2nd",   2),
      ChordTone("Perfect 5th", 7)
    )),
    ChordType("sus4", "Suspended 4th", List(
      ChordTone("Root",         0),
      ChordTone("Perfect 4th",  5),
      ChordTone("Perfect 5th",  7)
    )),
    ChordType("9", "Dominant 9th", List(
      ChordTone("Root",        0),
      ChordTone("Major 3rd",   4),
      ChordTone("Perfect 5th", 7),
      ChordTone("Minor 7th",   10),
      ChordTone("Major 9th",   14)
    )),
    ChordType("maj9", "Major 9th", List(
      ChordTone("Root",        0),
      ChordTone("Major 3rd",   4),
      ChordTone("Perfect 5th", 7),
      ChordTone("Major 7th",   11),
      ChordTone("Major 9th",   14)
    )),
    ChordType("m9", "Minor 9th", List(
      ChordTone("Root",        0),
      ChordTone("Minor 3rd",   3),
      ChordTone("Perfect 5th", 7),
      ChordTone("Minor 7th",   10),
      ChordTone("Major 9th",   14)
    )),
    ChordType("6", "Major 6th", List(
      ChordTone("Root",        0),
      ChordTone("Major 3rd",   4),
      ChordTone("Perfect 5th", 7),
      ChordTone("Major 6th",   9)
    )),
    ChordType("m6", "Minor 6th", List(
      ChordTone("Root",        0),
      ChordTone("Minor 3rd",   3),
      ChordTone("Perfect 5th", 7),
      ChordTone("Major 6th",   9)
    )),
    ChordType("add9", "Add9", List(
      ChordTone("Root",        0),
      ChordTone("Major 3rd",   4),
      ChordTone("Perfect 5th", 7),
      ChordTone("Major 9th",   14)
    )),
    ChordType("madd9", "Minor Add9", List(
      ChordTone("Root",        0),
      ChordTone("Minor 3rd",   3),
      ChordTone("Perfect 5th", 7),
      ChordTone("Major 9th",   14)
    )),
    ChordType("13", "Dominant 13th", List(
      ChordTone("Root",        0),
      ChordTone("Major 3rd",   4),
      ChordTone("Perfect 5th", 7),
      ChordTone("Minor 7th",   10),
      ChordTone("Major 9th",   14),
      ChordTone("Major 13th",  21)
    )),
    ChordType("7sus4", "Dominant 7th Sus4", List(
      ChordTone("Root",         0),
      ChordTone("Perfect 4th",  5),
      ChordTone("Perfect 5th",  7),
      ChordTone("Minor 7th",    10)
    ))
  )

  val allRoots: List[String] = List(
    "C","C#","Db","D","D#","Eb","E","F","F#","Gb","G","G#","Ab","A","A#","Bb","B"
  )

  // ── Quiz state ────────────────────────────────────────────────────────────

  case class QuizStats(correct: Int = 0, total: Int = 0) {
    def pct: Int = if (total == 0) 0 else (correct * 100) / total
    def summary: String = s"$correct/$total ($pct%)"
  }

  // ── Helpers ───────────────────────────────────────────────────────────────

  val rng = new Random()

  def safeReadLine(): String = {
    val line = StdIn.readLine()
    if (line == null) { System.exit(0); "" } else line.trim
  }


  def randomChord(): (String, ChordType) = {
    val root      = allRoots(rng.nextInt(allRoots.size))
    val chordType = chordTypes(rng.nextInt(chordTypes.size))
    (root, chordType)
  }

  def notesFor(root: String, ct: ChordType): List[(ChordTone, String)] =
    ct.tones.map(t => t -> noteAt(root, t.semitones % 12))

  def normalize(s: String): String =
    s.trim
     .replace("♭", "b")
     .replace("♯", "#")
     .replaceAll("\\s+", " ")
     .toLowerCase

  /** Accept both enharmonic spellings, e.g. C# == Db */
  def notesMatch(input: String, expected: String): Boolean = {
    val ni = normalize(input)
    val ne = normalize(expected)
    if (ni == ne) return true
    // Check enharmonic equivalence
    val idxI = enharmonicIndex(input.trim)
    val idxE = enharmonicIndex(expected.trim)
    idxI >= 0 && idxE >= 0 && idxI == idxE
  }

  // ── Quiz modes ────────────────────────────────────────────────────────────

  /** Ask user to name ALL notes in the chord */
  def quizAllNotes(root: String, ct: ChordType): Boolean = {
    val notes = notesFor(root, ct)
    println(s"\n  Chord: ${bold(root + ct.suffix)}  (${ct.description})")
    println(s"  Name all ${notes.size} notes (one per line, in any order):")
    print("  > ")

    val answers = (1 to notes.size).map { i =>
      val a = safeReadLine()
      if (i < notes.size) print("  > ")
      a
    }.toList

    val expectedNotes = notes.map(_._2)
    val matched       = answers.map(a => expectedNotes.exists(e => notesMatch(a, e)))
    val allCorrect    = matched.forall(identity) && answers.size == notes.size &&
                        answers.map(normalize).distinct.size == answers.size

    if (allCorrect) {
      println(s"\n  ${green("✓ Correct!")} All notes matched.")
    } else {
      println(s"\n  ${red("✗ Not quite.")} The notes are:")
      notes.foreach { case (tone, note) =>
        println(s"     ${tone.role.padTo(18, ' ')} → $note")
      }
    }
    allCorrect
  }

  /** Ask user to name a specific note by role */
  def quizOneRole(root: String, ct: ChordType): Boolean = {
    val notes  = notesFor(root, ct)
    val target = notes(rng.nextInt(notes.size))
    val (tone, expected) = target

    println(s"\n  Chord: ${bold(root + ct.suffix)}  (${ct.description})")
    println(s"  What note is the ${bold(tone.role)}?")
    print("  > ")
    val answer = safeReadLine()

    if (notesMatch(answer, expected)) {
      println(s"  ${green("✓ Correct!")} The ${tone.role} is $expected.")
      true
    } else {
      println(s"  ${red(s"✗ Nope.")} The ${tone.role} of $root${ct.suffix} is $expected.")
      false
    }
  }

  /** Show chord, ask user to identify the chord type from its notes */
  def quizIdentify(root: String, ct: ChordType): Boolean = {
    val notes = notesFor(root, ct)
    println(s"\n  Notes: ${bold(notes.map(_._2).mkString(", "))}")
    println(s"  What chord is this? (e.g. ${root}maj7, ${root}m, ${root}7 …)")
    print("  > ")
    val answer = normalize(safeReadLine())

    val correctNames = List(
      normalize(root + ct.suffix),
      if (ct.suffix == "maj") normalize(root) else ""   // plain root = major
    ).filter(_.nonEmpty)

    val correct = correctNames.contains(answer)
    if (correct) {
      println(s"  ${green("✓ Correct!")} It's ${root}${ct.suffix} (${ct.description}).")
    } else {
      println(s"  ${red("✗ No.")} It's ${bold(root + ct.suffix)} (${ct.description}).")
      notes.foreach { case (tone, note) =>
        println(s"     ${tone.role.padTo(18, ' ')} → $note")
      }
    }
    correct
  }

  // ── ANSI color helpers ────────────────────────────────────────────────────

  def bold(s: String)  = s"\u001b[1m$s\u001b[0m"
  def green(s: String) = s"\u001b[32m$s\u001b[0m"
  def red(s: String)   = s"\u001b[31m$s\u001b[0m"
  def cyan(s: String)  = s"\u001b[36m$s\u001b[0m"
  def yellow(s: String)= s"\u001b[33m$s\u001b[0m"

  // ── Difficulty filter ─────────────────────────────────────────────────────

  val beginnerTypes  = List("maj","m","7","maj7","m7")
  val intermediateTypes = beginnerTypes ++ List("dim","aug","sus2","sus4","9","6","m6")

  def filteredChordTypes(level: Int): List[ChordType] = level match {
    case 1 => chordTypes.filter(ct => beginnerTypes.contains(ct.suffix))
    case 2 => chordTypes.filter(ct => intermediateTypes.contains(ct.suffix))
    case _ => chordTypes
  }

  // ── Main loop ─────────────────────────────────────────────────────────────

  def main(args: Array[String]): Unit = {
    println(cyan("""
  ╔══════════════════════════════════════════════╗
  ║         🎵  CHORD NOTE QUIZ  🎵              ║
  ║   Practice chord tones for improvisation     ║
  ╚══════════════════════════════════════════════╝"""))

    println("""
  QUIZ MODES
  ──────────
  1  Name ALL notes in the chord
  2  Name a specific note by its role
  3  Identify the chord from its notes
  4  Mix  (random mode each question)
""")
    print("  Choose mode [1-4, default 4]: ")
    val modeInput = safeReadLine()
    val mode = modeInput match {
      case "1" => 1; case "2" => 2; case "3" => 3; case _ => 4
    }

    println("""
  DIFFICULTY
  ──────────
  1  Beginner     (maj, m, 7, maj7, m7)
  2  Intermediate (+ dim, aug, sus, 9, 6)
  3  Advanced     (all chord types)
""")
    print("  Choose difficulty [1-3, default 2]: ")
    val diffInput = safeReadLine()
    val diff = diffInput match {
      case "1" => 1; case "3" => 3; case _ => 2
    }

    val pool = filteredChordTypes(diff)

    println(s"""
  ${yellow("Tips")}
  ────
  • Use sharps (C#) or flats (Db) — both accepted
  • Type ${yellow("hint")} during a question to see chord structure
  • Type ${yellow("skip")} to skip a question
  • Type ${yellow("quit")} or ${yellow("q")} to exit
  • Type ${yellow("stats")} to see your score
""")

    println("  " + "─" * 46)
    println("  Press Enter to start…")
    StdIn.readLine()

    var stats = QuizStats()
    var running = true

    while (running) {
      val (root, ct0) = randomChord()
      val ct = pool(rng.nextInt(pool.size))   // chord type from filtered pool

      val questionMode = if (mode == 4) rng.nextInt(3) + 1 else mode

      val result: Option[Boolean] = questionMode match {
        case 1 => Some(quizAllNotes(root, ct))
        case 2 => Some(quizOneRole(root, ct))
        case 3 => Some(quizIdentify(root, ct))
        case _ => None
      }

      result match {
        case Some(correct) =>
          stats = stats.copy(
            correct = stats.correct + (if (correct) 1 else 0),
            total   = stats.total + 1
          )
          println(s"  Score so far: ${stats.summary}")
        case None =>
      }

      println()
      print("  [Enter] next  |  [q] quit  |  [stats] score  > ")
      val cmd = safeReadLine().toLowerCase
      cmd match {
        case "q" | "quit" | "exit" => running = false
        case "stats" =>
          println(s"\n  ${bold("Your score:")} ${stats.summary}")
        case _ =>
      }
    }

    println(s"""
  ${cyan("─" * 48)}
  ${bold("Final score:")} ${stats.summary}
  Thanks for practicing! 🎸
  ${cyan("─" * 48)}
""")
  }
}