// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.optimize

object SatExpr:
  case class Literal(id: String, negated: Boolean) extends InSatModel, InSatObj:
    def unary_! = Literal(id, !negated)
    def |(other: Literal): AtLeastOne = AtLeastOne(this, List(other))
    def |(other: AtLeastOne): AtLeastOne = other | this
    def *(w: Int): Sum = Sum(w -> this, Nil)
    def +(other: Literal): Sum = Sum(1 -> this, List(1 -> other))
    def +(other: Sum): Sum = other + this
    def ~~(other: AtMostOne): AtMostOne = other ~~ this
    def ~~(other: ExactlyOne): ExactlyOne = other ~~ this
    def ^(other: Literal): XOR = XOR(this, other)
  end Literal

  object Literal:
    extension [T: Numeric as N](t: T) def *(l: Literal): Sum = l * N.toInt(t)
    extension (ls: Seq[Literal])
      def sumAll = SatSyntax.sum(ls.head, ls.tail*)
      def atLeastOne: AtLeastOne = SatSyntax.atLeastOne(ls.head, ls.tail*)
      def atMostOne: AtMostOne = SatSyntax.atMostOne(ls.head, ls.tail*)
      def exactlyOne: ExactlyOne = SatSyntax.exactlyOne(ls.head, ls.tail*)

  case class AtLeastOne(l: Literal, ls: List[Literal]) extends InSatModel:
    def |(other: Literal) = AtLeastOne(other, l :: ls)
    def |(other: AtLeastOne) = AtLeastOne(l, other.l :: ls ::: other.ls)
  case class AtMostOne(l: Literal, ls: List[Literal]) extends InSatModel:
    def ~~(other: Literal): AtMostOne = AtMostOne(other, l :: ls)
    def ~~(other: AtMostOne): AtMostOne = AtMostOne(l, other.l :: ls ::: other.ls)
  case class ExactlyOne(l: Literal, ls: List[Literal]) extends InSatModel:
    def ~~(other: Literal): ExactlyOne = ExactlyOne(other, l :: ls)
    def ~~(other: ExactlyOne): ExactlyOne = ExactlyOne(l, other.l :: ls ::: other.ls)

  case class XOR(a: Literal, b: Literal) extends InSatModel

  case class Sum(x: (Int, Literal), xs: List[(Int, Literal)]) extends InSatObj:
    def +(other: Literal): Sum = Sum(1 -> other, x :: xs)
    def +(other: Sum): Sum = Sum(x, other.x :: xs ::: other.xs)
    def *(w: Int): Sum = Sum(x._1 * w -> x._2, xs.map((wy, y) => w * wy -> y))

    def <(other: IntExpr) = LinConstraint.LessThan(this, other)
    def <=(other: IntExpr) = LinConstraint.LessOrEqual(this, other)
    def ==(other: IntExpr) = LinConstraint.EqualTo(this, other)
    def >=(other: IntExpr) = LinConstraint.GreaterOrEqual(this, other)
    def >(other: IntExpr) = LinConstraint.GreaterThan(this, other)
    def <(other: Int) = LinConstraint.LessThan(this, IntExpr.Const(other))
    def <=(other: Int) = LinConstraint.LessOrEqual(this, IntExpr.Const(other))
    def ==(other: Int) = LinConstraint.EqualTo(this, IntExpr.Const(other))
    def >=(other: Int) = LinConstraint.GreaterOrEqual(this, IntExpr.Const(other))
    def >(other: Int) = LinConstraint.GreaterThan(this, IntExpr.Const(other))
  end Sum

  enum IntExpr extends InSatObj:
    case Const(i: Int)
    case Var(id: String, lb: Int, ub: Int)

    def <(other: Sum) = LinConstraint.GreaterThan(other, this)
    def <=(other: Sum) = LinConstraint.GreaterOrEqual(other, this)
    def ==(other: Sum) = other == this
    def >=(other: Sum) = LinConstraint.LessOrEqual(other, this)
    def >(other: Sum) = LinConstraint.LessThan(other, this)

  enum LinConstraint extends InSatModel:
    case LessThan(s: Sum, i: IntExpr)
    case LessOrEqual(s: Sum, i: IntExpr)
    case EqualTo(s: Sum, i: IntExpr)
    case GreaterThan(s: Sum, i: IntExpr)
    case GreaterOrEqual(s: Sum, i: IntExpr)

  sealed trait InSatModel
  sealed trait InSatObj
end SatExpr
