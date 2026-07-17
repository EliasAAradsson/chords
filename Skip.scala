final case class Skip(
  val message: String = "Question skipped", 
  val cause: Throwable = None.orNull
) extends Exception(message, cause) 
