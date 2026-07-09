package chunkychains.optimize

object variable:
  def cont(id: String): BaseWord[Double] { type Out = LinearExpr } = new BaseWord[Double]:
    type Out = LinearExpr
    private[variable] val _id: String = id
    infix def between(lower: Double) = new BetweenWord[LinearExpr, Double]:
      type Out = LinearExpr
      infix def and(upper: Double) = LinearExpr(id, isInt = false, lower, upper)
    infix def atMost(upper: Double) = LinearExpr(id, isInt = false, Double.NegativeInfinity, upper)
    infix def atLeast(lower: Double) = LinearExpr(id, isInt = false, lower, Double.PositiveInfinity)

  def int(id: String): BaseWord[Int] { type Out = LinearExpr } = new BaseWord[Int]:
    type Out = LinearExpr
    private[variable] val _id: String = id
    infix def between(lower: Int) = new BetweenWord[LinearExpr, Int]:
      type Out = LinearExpr
      infix def and(upper: Int) = LinearExpr(id, isInt = true, lower.toDouble, upper.toDouble)
    infix def atMost(upper: Int) =
      LinearExpr(id, isInt = true, Double.NegativeInfinity, upper.toDouble)
    infix def atLeast(lower: Int) =
      LinearExpr(id, isInt = true, lower.toDouble, Double.PositiveInfinity)

  def bin(id: String) = ???

  sealed trait BaseWord[N]:
    type Out
    private[variable] val _id: String
    infix def between(lower: N): BetweenWord[Out, N]
    infix def atMost(upper: N): Out
    infix def atLeast(upper: N): Out

  sealed trait BetweenWord[T, N]:
    infix def and(upper: N): T

  object BaseWord:
    given ToNumVar: Conversion[BaseWord[Double] { type Out = LinearExpr }, LinearExpr] with
      def apply(word: BaseWord[Double] { type Out = LinearExpr }): LinearExpr =
        LinearExpr(word._id, isInt = false, Double.NegativeInfinity, Double.PositiveInfinity)
    given ToIntVar: Conversion[BaseWord[Int] { type Out = LinearExpr }, LinearExpr] with
      def apply(word: BaseWord[Int] { type Out = LinearExpr }): LinearExpr =
        LinearExpr(word._id, isInt = true, Double.NegativeInfinity, Double.PositiveInfinity)
end variable
