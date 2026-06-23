/**
  * Music theory primitives
  */
object Notes:  

  /** The seven letter names in ascending diatonic order. */
  val letters: Vector[Char] = Vector('C','D','E','F','G','A','B')

  val allRoots: List[String] = List("C","C#","Db","D","D#","Eb","E","F","F#","Gb","G","G#","Ab","A","A#","Bb","B")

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
