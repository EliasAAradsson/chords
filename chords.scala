import scala.io.StdIn
import scala.util.Random
import ChordType.fromString

// ── Music theory primitives ───────────────────────────────────────────────

/** The seven letter names in ascending diatonic order. */
val letters: Vector[Char] = Vector('C','D','E','F','G','A','B')

/** Semitones above C for each natural letter name. */
val letterSemitones: Map[Char, Int] =
  Map('C'->0, 'D'->2, 'E'->4, 'F'->5, 'G'->7, 'A'->9, 'B'->11)

/** Parse a note name into (letter, accidentalOffset).
 *  e.g. "C#" -> ('C', +1),  "Bb" -> ('B', -1),  "Ebb" -> ('E', -2) */
def parseNote(note: String): (Char, Int) =
  val letter = note.head.toUpper
  val acc = note.tail.foldLeft(0):
    case (n, '#') => n + 1
    case (n, 'b') => n - 1
    case (n,  _ ) => n
  (letter, acc)

/** Semitone pitch-class (0–11) of a note string. */
def enharmonicIndex(note: String): Int =
  val (letter, acc) = parseNote(note)
  ((letterSemitones(letter) + acc) % 12 + 12) % 12

/** Spell the note that lies `semitones` above `root`, using the diatonic
 *  letter that corresponds to `diatonicDegree` (1-based: 1=root, 2=2nd, …
 *  9=9th, 13=13th).  Compound degrees are folded to their simple equivalent
 *  for letter selection (9→2, 13→6), then whatever accidental is needed to
 *  hit the exact semitone target is appended.
 */
def spellInterval(root: String, semitones: Int, diatonicDegree: Int): String =
  val (rootLetter, rootAcc) = parseNote(root)
  val rootLetterIdx  = letters.indexOf(rootLetter)
  // Fold compound degrees: 9→2, 11→4, 13→6
  val simpleDegree   = if diatonicDegree > 7 then diatonicDegree - 7 else diatonicDegree
  val targetLetterIdx = (rootLetterIdx + simpleDegree - 1) % 7
  val targetLetter    = letters(targetLetterIdx)
  // Pitch-class of the root
  val rootPc    = ((letterSemitones(rootLetter) + rootAcc) % 12 + 12) % 12
  // Desired pitch-class of the spelled note
  val targetPc  = (rootPc + semitones) % 12
  // Natural pitch-class of the target letter
  val naturalPc = letterSemitones(targetLetter)
  // Accidental needed: delta in [−6, +6] range so we get the closest spelling
  val raw = ((targetPc - naturalPc) % 12 + 12) % 12
  val acc = if raw <= 6 then raw else raw - 12
  val accStr = if acc > 0 then "#" * acc else "b" * (-acc)
  s"$targetLetter$accStr"

/** True iff two note strings are enharmonically equal (same pitch-class). */
def notesAreEnharmonic(a: String, b: String): Boolean =
  enharmonicIndex(a) == enharmonicIndex(b)

// ── Chord role descriptors ────────────────────────────────────────────────

/** @param diatonicDegree  1-based scale degree (1=root, 2=2nd, 3=3rd … 9=9th, 13=13th).
 *                         Drives the correct letter-name selection in spellInterval. */
case class ChordTone(role: String, semitones: Int, diatonicDegree: Int)

// ── Chord type definitions ────────────────────────────────────────────────

case class ChordType(
  suffix: String,
  description: String,
  tones: List[ChordTone]
)

object ChordType:
  import scala.util.boundary, boundary.break

  def fromString(input: String): Option[ChordType] = 
    boundary:
      for ct <- chordTypes do 
        if ct.suffix == input then break(Some(ct))
      None

  val chordTypes: List[ChordType] = List(
    ChordType("maj", "Major", List(
      ChordTone("Root",        0,  1),
      ChordTone("Major 3rd",   4,  3),
      ChordTone("Perfect 5th", 7,  5)
    )),
    ChordType("m", "Minor", List(
      ChordTone("Root",        0,  1),
      ChordTone("Minor 3rd",   3,  3),
      ChordTone("Perfect 5th", 7,  5)
    )),
    ChordType("7", "Dominant 7th", List(
      ChordTone("Root",        0,  1),
      ChordTone("Major 3rd",   4,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Minor 7th",   10, 7)
    )),
    ChordType("maj7", "Major 7th", List(
      ChordTone("Root",        0,  1),
      ChordTone("Major 3rd",   4,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Major 7th",   11, 7)
    )),
    ChordType("m7", "Minor 7th", List(
      ChordTone("Root",        0,  1),
      ChordTone("Minor 3rd",   3,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Minor 7th",   10, 7)
    )),
    ChordType("dim", "Diminished", List(
      ChordTone("Root",           0, 1),
      ChordTone("Minor 3rd",      3, 3),
      ChordTone("Diminished 5th", 6, 5)
    )),
    ChordType("dim7", "Diminished 7th", List(
      ChordTone("Root",           0, 1),
      ChordTone("Minor 3rd",      3, 3),
      ChordTone("Diminished 5th", 6, 5),
      ChordTone("Diminished 7th", 9, 7)
    )),
    ChordType("m7b5", "Half-Diminished (m7♭5)", List(
      ChordTone("Root",           0,  1),
      ChordTone("Minor 3rd",      3,  3),
      ChordTone("Diminished 5th", 6,  5),
      ChordTone("Minor 7th",      10, 7)
    )),
    ChordType("aug", "Augmented", List(
      ChordTone("Root",          0, 1),
      ChordTone("Major 3rd",     4, 3),
      ChordTone("Augmented 5th", 8, 5)
    )),
    ChordType("sus2", "Suspended 2nd", List(
      ChordTone("Root",        0, 1),
      ChordTone("Major 2nd",   2, 2),
      ChordTone("Perfect 5th", 7, 5)
    )),
    ChordType("sus4", "Suspended 4th", List(
      ChordTone("Root",        0, 1),
      ChordTone("Perfect 4th", 5, 4),
      ChordTone("Perfect 5th", 7, 5)
    )),
    ChordType("9", "Dominant 9th", List(
      ChordTone("Root",        0,  1),
      ChordTone("Major 3rd",   4,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Minor 7th",   10, 7),
      ChordTone("Major 9th",   14, 9)
    )),
    ChordType("maj9", "Major 9th", List(
      ChordTone("Root",        0,  1),
      ChordTone("Major 3rd",   4,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Major 7th",   11, 7),
      ChordTone("Major 9th",   14, 9)
    )),
    ChordType("m9", "Minor 9th", List(
      ChordTone("Root",        0,  1),
      ChordTone("Minor 3rd",   3,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Minor 7th",   10, 7),
      ChordTone("Major 9th",   14, 9)
    )),
    ChordType("6", "Major 6th", List(
      ChordTone("Root",        0, 1),
      ChordTone("Major 3rd",   4, 3),
      ChordTone("Perfect 5th", 7, 5),
      ChordTone("Major 6th",   9, 6)
    )),
    ChordType("m6", "Minor 6th", List(
      ChordTone("Root",        0, 1),
      ChordTone("Minor 3rd",   3, 3),
      ChordTone("Perfect 5th", 7, 5),
      ChordTone("Major 6th",   9, 6)
    )),
    ChordType("add9", "Add9", List(
      ChordTone("Root",        0,  1),
      ChordTone("Major 3rd",   4,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Major 9th",   14, 9)
    )),
    ChordType("madd9", "Minor Add9", List(
      ChordTone("Root",        0,  1),
      ChordTone("Minor 3rd",   3,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Major 9th",   14, 9)
    )),
    ChordType("13", "Dominant 13th", List(
      ChordTone("Root",        0,  1),
      ChordTone("Major 3rd",   4,  3),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Minor 7th",   10, 7),
      ChordTone("Major 9th",   14, 9),
      ChordTone("Major 13th",  21, 13)
    )),
    ChordType("7sus4", "Dominant 7th Sus4", List(
      ChordTone("Root",        0,  1),
      ChordTone("Perfect 4th", 5,  4),
      ChordTone("Perfect 5th", 7,  5),
      ChordTone("Minor 7th",   10, 7)
    ))
  )

val allRoots: List[String] = List(
  "C","C#","Db","D","D#","Eb","E","F","F#","Gb","G","G#","Ab","A","A#","Bb","B"
)

// ── Quiz state ────────────────────────────────────────────────────────────

case class QuizStats(correct: Int = 0, total: Int = 0):
  def pct: Int = if total == 0 then 0 else (correct * 100) / total
  def summary: String = s"$correct/$total ($pct%)"

// ── Helpers ───────────────────────────────────────────────────────────────

val rng = new Random()

def randomChord(): (String, ChordType) =
  val root      = allRoots(rng.nextInt(allRoots.size))
  val chordType = ChordType.chordTypes(rng.nextInt(ChordType.chordTypes.size))
  (root, chordType)

def notesFor(root: String, ct: ChordType): List[(ChordTone, String)] =
  ct.tones.map(t => t -> spellInterval(root, t.semitones, t.diatonicDegree))

def normalize(s: String): String =
  s.trim
    .replace("♭", "b")
    .replace("♯", "#")
    .replaceAll("\\s+", " ")
    .toLowerCase

/** Accept the theoretically correct spelling OR any enharmonic equivalent.
 *  The quiz always *shows* the correct spelling; this just avoids penalising
 *  a student who writes Db instead of C#, etc. */
def notesMatch(input: String, expected: String): Boolean =
  normalize(input) == normalize(expected) ||
  notesAreEnharmonic(input.trim, expected.trim)

// ── Quiz modes ────────────────────────────────────────────────────────────

/** Ask user to name ALL notes in the chord */
def quizAllNotes(root: String, ct: ChordType): Boolean =
  val notes = notesFor(root, ct)
  println(s"\nChord: ${bold(root + ct.suffix)}  (${ct.description})")
  println(s"Name all ${notes.size} notes (one per line, in any order):")
  print("> ")

  val answers = (1 to notes.size).map { i =>
    val a = StdIn.readLine()
    if (i < notes.size) print("> ")
    a
  }.toList

  val expectedNotes = notes.map(_._2)
  val matched       = answers.map(a => expectedNotes.exists(e => notesMatch(a, e)))
  val allCorrect    = matched.forall(identity) && answers.size == notes.size &&
                      answers.map(normalize).distinct.size == answers.size

  if (allCorrect) then
    println(s"\n${green("✓ Correct!")} All notes matched.")
  else
    println(s"\n${red("✗ Not quite.")} The notes are:")
    notes.foreach { case (tone, note) =>
      println(s"${tone.role.padTo(18, ' ')} → $note")
    }
  allCorrect

/** Ask user to name a specific note by role */
def quizOneRole(root: String, ct: ChordType): Boolean =
  val notes  = notesFor(root, ct)
  val target = notes(rng.nextInt(notes.size))
  val (tone, expected) = target

  println(s"\nChord: ${bold(root + ct.suffix)}  (${ct.description})")
  println(s"What note is the ${bold(tone.role)}?")
  print("> ")
  val answer = StdIn.readLine()

  if notesMatch(answer, expected) then
    println(s"${green("✓ Correct!")} The ${tone.role} is $expected.")
    true
  else
    println(s"${red(s"✗ Nope.")} The ${tone.role} of $root${ct.suffix} is $expected.")
    false

/** Show chord, ask user to identify the chord type from its notes */
def quizIdentify(root: String, ct: ChordType): Boolean =
  val notes = notesFor(root, ct)
  println(s"\nNotes: ${bold(notes.map(_._2).mkString(", "))}")
  println(s"What chord is this? (e.g. ${root}maj7, ${root}m, ${root}7 …)")
  print("> ")
  val answer = normalize(StdIn.readLine())

  val correctNames = List(
    normalize(root + ct.suffix),
    if (ct.suffix == "maj") normalize(root) else ""   // plain root = major
  ).filter(_.nonEmpty)

  val correct = correctNames.contains(answer)
  if correct then
    println(s"${green("✓ Correct!")} It's ${root}${ct.suffix} (${ct.description}).")
  else
    println(s"${red("✗ No.")} It's ${bold(root + ct.suffix)} (${ct.description}).")
    notes.foreach { case (tone, note) =>
      println(s"${tone.role.padTo(18, ' ')} → $note")
    }
  correct

def antiQuiz: Boolean = 
  val root = StdIn.readLine("What root?: ")
  val ct = ChordType.fromString(StdIn.readLine("What chord type?: ")).get // Will throw
  
  val notes = notesFor(root, ct)
  
  println(s"The notes are:")
  notes.foreach { case (tone, note) =>
    println(s"${tone.role.padTo(18, ' ')} → $note")
  }
  true

// ── ANSI color helpers ────────────────────────────────────────────────────

def bold(s: String)  = s"\u001b[1m$s\u001b[0m"
def green(s: String) = s"\u001b[32m$s\u001b[0m"
def red(s: String)   = s"\u001b[31m$s\u001b[0m"
def cyan(s: String)  = s"\u001b[36m$s\u001b[0m"
def yellow(s: String)= s"\u001b[33m$s\u001b[0m"

// ── Difficulty filter ─────────────────────────────────────────────────────

val beginnerTypes  = List("maj","m","7","maj7","m7")
val intermediateTypes = beginnerTypes ++ List("dim","aug","sus2","sus4","9","6","m6")

def filteredChordTypes(level: Int): List[ChordType] = level match
  case 1 => ChordType.chordTypes.filter(ct => beginnerTypes.contains(ct.suffix))
  case 2 => ChordType.chordTypes.filter(ct => intermediateTypes.contains(ct.suffix))
  case _ => ChordType.chordTypes

@main
def main: Unit =
  println(cyan(
    """╔══════════════════════════════════════════════╗
      |║         🎵  CHORD NOTE QUIZ  🎵              ║
      |╚══════════════════════════════════════════════╝""".stripMargin))

  println(
    """
    |QUIZ MODES
    |──────────
    |1  Name ALL notes in the chord
    |2  Name a specific note by its role
    |3  Identify the chord from its notes
    |4  Mix  (random mode each question)
    |5  Anti-Quiz (type a chord name, get the notes)
    |""".stripMargin)

  print("Choose mode [1-5, default 4]: ")

  val modeInput = StdIn.readLine()
  val mode = modeInput match
    case "1" => 1
    case "2" => 2
    case "3" => 3
    case "5" => 5
    case _   => 4

  println(
    """
    |DIFFICULTY
    |──────────
    |1  Beginner     (maj, m, 7, maj7, m7)
    |2  Intermediate (+ dim, aug, sus, 9, 6)
    |3  Advanced     (all chord types)
    |""".stripMargin)

  print("Choose difficulty [1-3, default 2]: ")

  val diffInput = StdIn.readLine()
  val diff = diffInput match
    case "1" => 1
    case "3" => 3
    case _ => 2

  val pool = filteredChordTypes(diff)

  println(s"""
    |${yellow("Tips")}
    |────
    |• Use sharps (C#) or flats (Db) — both accepted
    |• Type ${yellow("hint")} during a question to see chord structure
    |• Type ${yellow("skip")} to skip a question
    |• Type ${yellow("quit")} or ${yellow("q")} to exit
    |• Type ${yellow("stats")} to see your score
    |""".stripMargin)

  println("─" * 46)
  println("Press Enter to start!")

  StdIn.readLine()

  var stats = QuizStats()
  var running = true

  while running do
    val (root, ct0) = randomChord()
    val ct = pool(rng.nextInt(pool.size))   // chord type from filtered pool

    val questionMode = if mode == 4 then rng.nextInt(3) + 1 else mode

    val result: Option[Boolean] = questionMode match
      case 1 => Some(quizAllNotes(root, ct))
      case 2 => Some(quizOneRole(root, ct))
      case 3 => Some(quizIdentify(root, ct))
      case 5 => Some(antiQuiz)
      case _ => None

    result match
      case Some(correct) =>
        stats = stats.copy(
          correct = stats.correct + (if (correct) 1 else 0),
          total   = stats.total + 1
        )
        println(s"  Score so far: ${stats.summary}")
      case None => ()

    var exitMenu = false
    while !exitMenu do
      val cmd = StdIn.readLine("\n[Enter] next  |  [q] quit  |  [stats] score  > ").toLowerCase
      cmd match
        case "q" | "quit" => 
          running = false
          exitMenu = true
        case "stats" => 
          println(s"""
            \n  ${bold("Your score:")} ${stats.summary}""")
        case "" => 
          exitMenu = true
        case _ => 
          println(s"""
            \n  Invalid command. Please try again.""")
    end while
  
  end while

  println(s"""
    |${cyan("─" * 48)}
    |${bold("Final score:")} ${stats.summary}
    |Thanks for practicing!
    |${cyan("─" * 48)}
    |""".stripMargin)
