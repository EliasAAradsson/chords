import javax.sound.midi.*

object Synth:
  def playChord(root: String, ct: ChordType): Unit =
    playChord(root, ct, MidiSystem.getSynthesizer(), millis => Thread.sleep(millis))

  def playChord(
    root: String,
    ct: ChordType,
    synth: Synthesizer,
    pause: Long => Unit
  ): Unit =
    synth.open()
    try
      val channel = synth.getChannels.headOption.getOrElse(
        throw new MidiUnavailableException("No MIDI channels are available.")
      )
      val pitches = ct.tones.map(t => 60 + Notes.enharmonicIndex(root) + t.semitones)
      try
        pitches.foreach(channel.noteOn(_, 80))
        pause(1200)
      finally pitches.foreach(channel.noteOff)
    catch
      case e: MidiUnavailableException =>
        println(s"Unable to play chord: ${e.getMessage}")
    finally
      synth.close()