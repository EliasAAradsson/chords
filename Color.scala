/**
  * ANSI color helpers
  */
object Color:
  def bold(s: String)  = s"\u001b[1m$s\u001b[0m"
  def green(s: String) = s"\u001b[32m$s\u001b[0m"
  def red(s: String)   = s"\u001b[31m$s\u001b[0m"
  def cyan(s: String)  = s"\u001b[36m$s\u001b[0m"
  def yellow(s: String)= s"\u001b[33m$s\u001b[0m"
  def orange(s: String) = s"\u001b[38;2;255;165;0m$s\u001b[0m"