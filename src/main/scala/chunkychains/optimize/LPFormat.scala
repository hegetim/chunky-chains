// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.optimize

import scala.annotation.tailrec

object LPFormat:
  private def fmt(expr: LinearExpr): String = fmt.tupled(LinearExpr.normalized(expr).swap)

  private def fmt(coefficients: Map[String, Double], constant: Double): String =
    coefficients.toSeq.filter((_, c) => c != 0) match
      case Nil             => fmt(constant)
      case (id, c) :: tail =>
        (if c == 1 then id else if c == -1 then s"-$id" else s"${fmt(c)} $id") + tail
          .map: (id, c) =>
            if c == -1 then s" - $id"
            else if c < 0 then s" - ${fmt(-c)} $id"
            else if c == 1 then s" + $id"
            else s" + ${fmt(c)} $id"
          .mkString
          + (if constant == 0 then ""
             else if constant < 0 then s" - ${fmt(-constant)}"
             else s" + ${fmt(constant)}")

  private def fmt(cst: Constraint): String =
    val (cons, map) = LinearExpr.normalized(cst.lhs - cst.rhs)
    val operator = cst match
      case Constraint.LessThanOrEqual(_, _) => "<="
      case Constraint.Equal(_, _)           => "="
    s"${fmt(map, 0)} $operator ${fmt(-cons)}"

  private def fmt(c: Double): String =
    if c == 0 then "0" else if c.isWhole then c.toLong.toString else c.toString

  def apply(obj: LinearExpr, st: Seq[Constraint], maximize: Boolean = false) =
    val vars = collection.mutable.Map.empty[String, LinearExpr.Variable]

    @tailrec def mkVars(expr: Seq[LinearExpr]): Unit = expr match
      case Nil                                                  => ()
      case (v @ LinearExpr.Variable(id, isInt, lb, ub)) +: tail =>
        vars.updateWith(id):
          case Some(u) => Some(LinearExpr.Variable(id, u.isInt || isInt, lb max u.lb, ub min u.ub))
          case None    => Some(v)
        mkVars(tail)
      case LinearExpr.Sum(a, b) +: tail       => mkVars(a +: b +: tail)
      case LinearExpr.Scaled(_, expr) +: tail => mkVars(expr +: tail)
      case LinearExpr.Negated(expr) +: tail   => mkVars(expr +: tail)
      case _ +: tail                          => mkVars(tail)

    mkVars(obj +: st.flatMap(_.exprs))

    val ints = vars.values.filter(_.isInt).map(_.id)
    val bounds = vars.values
      .filter(v => v.lb != 0 || v.ub.isFinite)
      .map: v =>
        if v.lb.isFinite && v.ub.isFinite then s"${fmt(v.lb)} <= ${v.id} <= ${fmt(v.ub)}"
        else if v.lb.isFinite then s"${fmt(v.lb)} <= ${v.id} <= inf"
        else if v.ub.isFinite then s"-inf <= ${v.id} <= ${fmt(v.ub)}"
        else s"${v.id} free"

    s"""${if maximize then "Maximize" else "Minimize"}
        | ${fmt(obj)}
        |Subject to
        |${st.map(c => " " + fmt(c)).mkString("\n")}""".stripMargin
      + (if bounds.nonEmpty then s"\nBounds\n${bounds.map(" " + _).mkString("\n")}" else "")
      + (if ints.nonEmpty then s"\nGeneral\n ${ints.mkString(" ")}" else "")
      + "\nEnd"
  end apply
end LPFormat
