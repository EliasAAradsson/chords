import scala.io.StdIn
import scala.util.Random
import ChordType.fromString
import scala.util.Try
import javax.sound.midi.*
import scala.collection.JavaConverters.*

// ── Chord role descriptors ────────────────────────────────────────────────

/** @param diatonicDegree  1-based scale degree (1=root, 2=2nd, 3=3rd … 9=9th, 13=13th).
 *                         Drives the correct letter-name selection in spellInterval. 
 */
case class ChordTone(role: String, semitones: Int, diatonicDegree: Int)



// ── Helpers ───────────────────────────────────────────────────────────────

val rng = new Random()

def randomRoot(): String =
  Notes.allRoots(rng.nextInt(Notes.allRoots.size))
  
def notesFor(root: String, ct: ChordType): List[(ChordTone, String)] =
  ct.tones.map(t => t -> Notes.spellInterval(root, t.semitones, t.diatonicDegree))

def normalize(s: String): String =
  s.trim
    .replace("♭", "b")
    .replace("♯", "#")
    .replaceAll("\\s+", " ")
    .toLowerCase

def playChord(root: String, ct: ChordType): Unit =
  val synth = MidiSystem.getSynthesizer()
  synth.open()
  try
    val channels = java.util.Arrays.asList(synth.getChannels*).asScala
    val channel = channels.headOption.getOrElse(
      throw new MidiUnavailableException("No MIDI channels are available.")
    )
    val pitches = ct.tones.map(t => 60 + Notes.enharmonicIndex(root) + t.semitones)
    try
      pitches.foreach(channel.noteOn(_, 80))
      Thread.sleep(1200)
    finally pitches.foreach(channel.noteOff)
  finally
    synth.close()

@throws[Skip]
def skipRead(root: String, ct: ChordType): String =
  var input = StdIn.readLine().trim()
  while input.equalsIgnoreCase("play") do
    try playChord(root, ct)
    catch
      case e: MidiUnavailableException =>
        println(s"Unable to play chord: ${e.getMessage}")
    print("> ")
    input = StdIn.readLine().trim()
  if input.equalsIgnoreCase("skip") then throw Skip()
  input

/** Accept the theoretically correct spelling OR any enharmonic equivalent.
 *  The quiz always *shows* the correct spelling; this just avoids penalising
 *  a student who writes Db instead of C#, etc. */
def notesMatch(input: String, expected: String): Boolean =
  normalize(input) == normalize(expected) ||
  Notes.notesAreEnharmonic(input.trim, expected.trim)

// ── Quiz modes ────────────────────────────────────────────────────────────

/** Ask user to name ALL notes in the chord */
@throws[Skip]
def quizAllNotes(root: String, ct: ChordType): Boolean =
  val notes = notesFor(root, ct)
  println(s"\nChord: ${Color.bold(root + ct.suffix)}  (${ct.description})")
  println(s"Name all ${notes.size} notes (one per line, in any order):")
  print("> ")

  val answers = (1 to notes.size).map { i =>
    val a = skipRead(root, ct)
    if (i < notes.size) print("> ")
    a
  }.toList

  val expectedNotes = notes.map(_._2)
  val allCorrect    = Try(answers.map(a => expectedNotes.exists(e => notesMatch(a, e))).forall(identity)).getOrElse(false) 
                      && answers.size == notes.size 
                      && answers.map(normalize).distinct.size == answers.size

  if (allCorrect) then
    println(s"\n${Color.green("✓ Correct!")} All notes matched.")
  else
    println(s"\n${Color.red("✗ Not quite.")} The notes are:")
    notes.foreach { case (tone, note) =>
      println(s"${tone.role.padTo(18, ' ')} → $note")
    }
  allCorrect

/** Ask user to name a specific note by role */
@throws[Skip]
def quizOneRole(root: String, ct: ChordType): Boolean =
  val notes  = notesFor(root, ct)
  val target = notes(rng.nextInt(notes.size))
  val (tone, expected) = target

  println(s"\nChord: ${Color.bold(root + ct.suffix)}  (${ct.description})")
  println(s"What note is the ${Color.bold(tone.role)}?")
  print("> ")
  val answer = skipRead(root, ct)

  if Try(notesMatch(answer, expected)).getOrElse(false) then
    println(s"${Color.green("✓ Correct!")} The ${tone.role} is $expected.")
    true
  else
    println(s"${Color.red(s"✗ Nope.")} The ${tone.role} of $root${ct.suffix} is $expected.")
    false

/** Show chord, ask user to identify the chord type from its notes */
@throws[Skip]
def quizIdentify(root: String, ct: ChordType): Boolean =
  val notes = notesFor(root, ct)
  println(s"\nNotes: ${Color.bold(notes.map(_._2).mkString(", "))}")
  println(s"What chord is this? (e.g. ${root}maj7, ${root}m, ${root}7 …)")
  print("> ")
  val answer = normalize(skipRead(root, ct))

  val correctNames = List(
    normalize(root + ct.suffix),
    if (ct.suffix == "maj") normalize(root) else ""   // plain root = major
  ).filter(_.nonEmpty)

  val correct = correctNames.contains(answer)
  if correct then
    println(s"${Color.green("✓ Correct!")} It's ${root}${ct.suffix} (${ct.description}).")
  else
    println(s"${Color.red("✗ No.")} It's ${Color.bold(root + ct.suffix)} (${ct.description}).")
    notes.foreach { case (tone, note) =>
      println(s"${tone.role.padTo(18, ' ')} → $note")
    }
  correct


// ── Difficulty filter ─────────────────────────────────────────────────────

val beginnerTypes  = List("maj","m","7","maj7","m7")
val intermediateTypes = beginnerTypes ++ List("dim","aug","sus2","sus4","9","6","m6")

def filteredChordTypes(level: Int): List[ChordType] = level match
  case 1 => ChordType.chordTypes.filter(ct => beginnerTypes.contains(ct.suffix))
  case 2 => ChordType.chordTypes.filter(ct => intermediateTypes.contains(ct.suffix))
  case _ => ChordType.chordTypes


def antiQuiz: Unit = 
  var running = true
  while running do

    StdIn.readLine("\n[Enter] next  |  [q] quit > ").toLowerCase match
      case "q" | "quit" => 
        running = false
      case _ =>
        val root = StdIn.readLine("What root?: ")
        val ct = ChordType.fromString(StdIn.readLine("What chord type?: ")) // Will throw

        if Notes.allRoots.contains(root) && ct.isDefined then
          println(s"\nThe notes are:")
          notesFor(root, ct.get).foreach { case (tone, note) =>
            println(s"${tone.role.padTo(18, ' ')} → $note")
          }
        else 
          println("\nInvalid root or chord type")

  println(s"""
    |${Color.cyan("─" * 48)}
    |Thanks for practicing!
    |${Color.cyan("─" * 48)}
    |""".stripMargin)        

def gameInit(mode: Int): Unit =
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

  println(s"""
    |${Color.yellow("Tips")}
    |────
    |• Use sharps (C#) or flats (Db) — both accepted
    |• Type ${Color.yellow("play")} during a question to hear the chord
    |• Type ${Color.yellow("skip")} during a question to skip it
    |• Type ${Color.yellow("quit")} or ${Color.yellow("q")} to exit
    |• Type ${Color.yellow("stats")} to see your score
    |""".stripMargin)

  println("─" * 46)
  println("Press Enter to start!")

  StdIn.readLine()

  gameLoop(mode, diff)

def gameLoop(mode: Int, diff: Int): Unit =
  
  var stats = QuizStats()
  var running = true
  val chordPool = filteredChordTypes(diff)

  while running do
    val root = randomRoot()
    val ct = chordPool(rng.nextInt(chordPool.size))   // chord type from filtered pool

    val questionMode = if mode == 4 then rng.nextInt(3) + 1 else mode

    try
      val result: Option[Boolean] = questionMode match
        case 1 => Some(quizAllNotes(root, ct))
        case 2 => Some(quizOneRole(root, ct))
        case 3 => Some(quizIdentify(root, ct))
        case _ => None

      result match
        case Some(correct) =>
          stats = stats.copy(
            correct = stats.correct + (if (correct) 1 else 0),
            total   = stats.total + 1
          )
          println(s"  Score so far: ${stats.summary}")
        case None => ()
    catch
      case e: Skip => 
        println(s"\n${Color.orange(e.getMessage)}")

    var exitMenu = false
    while !exitMenu do
      val cmd = StdIn.readLine("\n[Enter] next  |  [q] quit  |  [stats] score  > ").toLowerCase
      cmd match
        case "q" | "quit" => 
          running = false
          exitMenu = true
        case "stats" => 
          println(s"""
            \n  ${Color.bold("Your score:")} ${stats.summary}""")
        case "" => 
          exitMenu = true
        case _ => 
          println(s"""
            \n  Invalid command. Please try again.""")
    end while
  
  end while

  println(s"""
    |${Color.cyan("─" * 48)}
    |${Color.bold("Final score:")} ${stats.summary}
    |Thanks for practicing!
    |${Color.cyan("─" * 48)}
    |""".stripMargin)

@main
def main: Unit =
  println(Color.cyan(
    """╔══════════════════════════════════════════════╗
      |║         🎵  CHORD NOTE QUIZ  🎵              ║
      |╚══════════════════════════════════════════════╝""".stripMargin))

  println(
    """
    |QUIZ MODES
    |──────────
    |0  Anti-Quiz (type a chord name, get the notes)
    |1  Name ALL notes in the chord
    |2  Name a specific note by its role
    |3  Identify the chord from its notes
    |4  Mix  (random mode each question)
    |""".stripMargin)

  print("Choose mode [0-4, default 4]: ")

  StdIn.readLine() match
    case "0" => antiQuiz
    case "1" => gameInit(1)
    case "2" => gameInit(2)
    case "3" => gameInit(3)
    case _   => gameInit(4)
    