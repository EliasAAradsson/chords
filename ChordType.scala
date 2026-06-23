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