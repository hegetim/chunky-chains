// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.optimize

import scala.annotation.targetName

object variable:
  def cont(id: String): BaseWord[Double] { type Out = LinearExpr } = new BaseWord[Double]:
    type Out = LinearExpr
    private[variable] val _id: String = id
    infix def between(lower: Double) = new BetweenWord[LinearExpr, Double]:
      infix def and(upper: Double) = LinearExpr(id, isInt = false, lower, upper)
    infix def atMost(upper: Double) = LinearExpr(id, isInt = false, Double.NegativeInfinity, upper)
    infix def atLeast(lower: Double) = LinearExpr(id, isInt = false, lower, Double.PositiveInfinity)

  def int(id: String): BaseWord[Int] { type Out = LinearExpr } = new BaseWord[Int]:
    type Out = LinearExpr
    private[variable] val _id: String = id
    infix def between(lower: Int) = new BetweenWord[LinearExpr, Int]:
      infix def and(upper: Int) = LinearExpr(id, isInt = true, lower.toDouble, upper.toDouble)
    infix def atMost(upper: Int) =
      LinearExpr(id, isInt = true, Double.NegativeInfinity, upper.toDouble)
    infix def atLeast(lower: Int) =
      LinearExpr(id, isInt = true, lower.toDouble, Double.PositiveInfinity)

  def bin(id: String) = SatExpr.Literal(id, negated = false)

  def satInt(id: String): BaseWord[Int] { type Out = SatExpr.IntExpr } = new BaseWord[Int]:
    type Out = SatExpr.IntExpr
    private[variable] val _id: String = id
    infix def between(lower: Int) = new BetweenWord[SatExpr.IntExpr, Int]:
      infix def and(upper: Int) = SatExpr.IntExpr.Var(id, lower, upper)
    infix def atMost(upper: Int) = SatExpr.IntExpr.Var(id, Int.MinValue, upper)
    infix def atLeast(lower: Int) = SatExpr.IntExpr.Var(id, lower, Int.MaxValue)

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

object SatSyntax:
  import SatExpr.*

  def atLeastOne(l: Literal, ls: Literal*) = AtLeastOne(l, ls.toList)
  def atMostOne(l: Literal, ls: Literal*) = AtMostOne(l, ls.toList)
  def exactlyOne(l: Literal, ls: Literal*) = ExactlyOne(l, ls.toList)

  def sum(l: Literal, ls: Literal*) = Sum(1 -> l, ls.toList.map(1 -> _))

  def hintBuilder = SatHintBuilder()
end SatSyntax

enum OptimizationResult[+T]:
  case Optimal(t: T)
  case Feasible(t: T, bestBound: Double)
  case Infeasible
  case Unknown
  case Error(msg: String)

  def fold[R](err: String => R)(f: T => R): R = this match
    case Optimal(solution) => f(solution)
    case Feasible(best, _) => f(best)
    case Infeasible        => err("INFEASIBLE")
    case Unknown           => err("UNKNOWN")
    case Error(msg)        => err(msg)

  def map[R](f: T => R): OptimizationResult[R] = this match
    case Optimal(solution)     => Optimal(f(solution))
    case Feasible(best, bound) => Feasible(f(best), bound)
    case Infeasible            => Infeasible
    case Unknown               => Unknown
    case Error(msg)            => Error[R](msg)

  def asOption = this match
    case Optimal(solution) => Some(solution)
    case Feasible(best, _) => Some(best)
    case Infeasible        => None
    case Unknown           => None
    case Error(_)          => None

  def getOrElseError = this match
    case Optimal(t)     => t
    case Feasible(t, _) => t
    case Infeasible     => sys.error("INFEASIBLE")
    case Unknown        => sys.error("UNKNOWN")
    case Error(msg)     => sys.error(msg)

  def status = this match
    case Optimal(_)     => "OPTIMAL"
    case Feasible(_, _) => "FEASIBLE"
    case Infeasible     => "INFEASIBLE"
    case Unknown        => "UNKNOWN"
    case Error(msg)     => s"ERROR: $msg"

end OptimizationResult

class SatHintBuilder():
  private val buffer = collection.mutable.HashMap.empty[String, Int]

  def update(ex: SatExpr.IntExpr, i: Int) = ex match
    case SatExpr.IntExpr.Const(_) =>
      println(s"[WARN] hint for const $ex (hint = $i)")
      this
    case SatExpr.IntExpr.Var(id, lb, ub) =>
      if lb > i || i > ub then println(s"[WARN] hint out of bounds for $ex (hint = $i)")
      buffer += id -> i
      this

  def update(ex: SatExpr.Literal, bool: Boolean) =
    buffer += ex.id -> (if ex.negated ^ bool then 1 else 0)
    this

  @targetName("addInt") def +=(tup: (SatExpr.IntExpr, Int)) = this(tup._1) = tup._2
  @targetName("addInts")
  def ++=(ts: Seq[(SatExpr.IntExpr, Int)]) = for (ex, i) <- ts do this(ex) = i
  @targetName("addBool") def +=(tup: (SatExpr.Literal, Boolean)) = this(tup._1) = tup._2
  @targetName("addBool")
  def ++=(ts: Seq[(SatExpr.Literal, Boolean)]) = for (ex, b) <- ts do this(ex) = b

  def mk = buffer.toMap
end SatHintBuilder
