case class QuizStats(correct: Int = 0, total: Int = 0):
  
  def pct: Int = if total == 0 then 0 else (correct * 100) / total
  
  def summary: String = s"$correct/$total ($pct%)"