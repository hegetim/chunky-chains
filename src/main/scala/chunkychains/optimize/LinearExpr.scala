// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package optimize

import scala.annotation.targetName

enum LinearExpr:
  case Const(value: Double)
  case Variable(id: String, isInt: Boolean, lb: Double, ub: Double)
  case Sum(a: LinearExpr, b: LinearExpr)
  case Scaled(lambda: Double, expr: LinearExpr)
  case Negated(expr: LinearExpr)

  @targetName("plus") def +(that: LinearExpr): LinearExpr = Sum(this, that)
  @targetName("plus") def +(that: Double): LinearExpr = Sum(this, LinearExpr(that))
  @targetName("minus") def -(that: LinearExpr): LinearExpr = Sum(this, -that)
  @targetName("minus") def -(that: Double): LinearExpr = Sum(this, LinearExpr(-that))
  @targetName("times") def *(lambda: Double): LinearExpr = Scaled(lambda, this)
  @targetName("div") def /(lambda: Double): LinearExpr = Scaled(1.0 / lambda, this)
  @targetName("negated") def unary_- : LinearExpr = Negated(this)

  @targetName("lessThanOrEqual") def <=(upper: LinearExpr) = Constraint.LessThanOrEqual(this, upper)
  @targetName("lessThanOrEqual") def <=(upper: Double) =
    Constraint.LessThanOrEqual(this, LinearExpr(upper))
  @targetName("greaterThanOrEqual") def >=(lower: LinearExpr) = lower <= this
  @targetName("greaterThanOrEqual") def >=(lower: Double) = lower <= this
  @targetName("equal") def ===(that: LinearExpr) = Constraint.Equal(this, that)
  @targetName("equal") def ===(that: Double) = Constraint.Equal(this, LinearExpr(that))
end LinearExpr

object LinearExpr:
  def apply(value: Double): LinearExpr = Const(value)
  def apply(id: String, isInt: Boolean, lb: Double, ub: Double): LinearExpr =
    Variable(id, isInt, lb, ub)

  extension (lambda: Double)
    @targetName("plus") def +(expr: LinearExpr): LinearExpr = Sum(LinearExpr(lambda), expr)
    @targetName("minus") def -(expr: LinearExpr): LinearExpr = Sum(LinearExpr(lambda), -expr)
    @targetName("times") def *(expr: LinearExpr): LinearExpr = Scaled(lambda, expr)
    @targetName("div") def /(expr: LinearExpr): LinearExpr = Scaled(1.0 / lambda, expr)
    @targetName("lessThanOrEqual") def <=(upper: LinearExpr) =
      Constraint.LessThanOrEqual(LinearExpr(lambda), upper)
    @targetName("greaterThanOrEqual") def >=(lower: LinearExpr) = lower <= lambda
    @targetName("equal") def ===(that: LinearExpr) = Constraint.Equal(LinearExpr(lambda), that)

  extension (exprs: Seq[LinearExpr])
    def sumAll: LinearExpr = exprs match
      case Seq()     => LinearExpr(0.0)
      case Seq(e)    => e
      case Seq(a, b) => a + b
      case _         =>
        val n = exprs.length
        val (left, right) = exprs.splitAt(n / 2)
        left.sumAll + right.sumAll

  def normalized(expr: LinearExpr): (Double, Map[String, Double]) =
    def go(scale: Double, next: LinearExpr): (Double, Map[String, Double]) = next match
      case Const(value)          => (value * scale, Map.empty)
      case Variable(id, _, _, _) => (0.0, Map(id -> scale))
      case Sum(a, b)             =>
        val (av, am) = go(scale, a)
        val (bv, bm) = go(scale, b)
        (av + bv, am ++ bm.map((k, v) => k -> (v + am.getOrElse(k, 0.0))))
      case Scaled(lambda, expr) => go(scale * lambda, expr)
      case Negated(expr)        => go(-scale, expr)

    go(1.0, expr)
  end normalized
end LinearExpr

enum Constraint:
  case LessThanOrEqual(expr: LinearExpr, upper: LinearExpr)
  case Equal(a: LinearExpr, b: LinearExpr)

  def exprs: Seq[LinearExpr] = this match
    case LessThanOrEqual(expr, upper) => Seq(expr, upper)
    case Equal(a, b)                  => Seq(a, b)

  def lhs = this match
    case LessThanOrEqual(expr, _) => expr
    case Equal(a, _)              => a
  def rhs = this match
    case LessThanOrEqual(_, upper) => upper
    case Equal(_, b)               => b
end Constraint
