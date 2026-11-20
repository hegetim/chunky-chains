// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.optimize

import com.google.ortools.linearsolver as lin
import com.google.ortools.sat
import concurrent.duration.Duration

import annotation.tailrec
import chunkychains.PathUtils

object ORTools:
  enum MilpSolver:
    case SCIP, CBC, BOP, `CP-SAT`

  case class Settings(
      numThreads: Int,
      timeLimit: Duration,
      verbose: Boolean,
      extraParams: String
  )

  val defaults =
    Settings(numThreads = 0, timeLimit = Duration.Inf, verbose = true, extraParams = "")

  def solveMilp(
      obj: LinearExpr,
      st: Seq[Constraint],
      maximize: Boolean = false,
      use: MilpSolver = MilpSolver.SCIP,
      settings: Settings = defaults,
      hints: Map[String, Double] = Map.empty
  ) =
    com.google.ortools.Loader.loadNativeLibraries()
    val solver = lin.MPSolver.createSolver(use.toString)
    assert(solver != null, "Could not create solver")
    if settings.numThreads > 0 then solver.setNumThreads(settings.numThreads)
    if settings.timeLimit.isFinite then solver.setTimeLimit(settings.timeLimit.toMillis)
    if settings.verbose then solver.enableOutput()
    else solver.suppressOutput()
    val vars = mkMilpVars(solver, obj +: st.flatMap(_.exprs))
    for cstr <- st do mkMilpConstraint(solver, vars, cstr)
    mkMilpObjective(solver, vars, obj, maximize)
    val (hintVars, hintVals) =
      vars.filter((id, _) => hints.contains(id)).map((id, v) => v -> hints(id)).unzip
    if hints.nonEmpty then solver.setHint(hintVars.toArray, hintVals.toArray)
    if settings.extraParams.nonEmpty then
      solver.setSolverSpecificParametersAsString(settings.extraParams)
    solver.solve() match
      case lin.MPSolver.ResultStatus.OPTIMAL =>
        OptimizationResult.Optimal(mkSolution(vars, solver))
      case lin.MPSolver.ResultStatus.FEASIBLE =>
        OptimizationResult.Feasible(mkSolution(vars, solver), solver.objective.bestBound)
      case lin.MPSolver.ResultStatus.INFEASIBLE => OptimizationResult.Infeasible
      case lin.MPSolver.ResultStatus.NOT_SOLVED => OptimizationResult.Unknown
      case status                               => OptimizationResult.Error(status.toString)
    end match
  end solveMilp

  private def mkSolution(vars: Map[String, lin.MPVariable], solver: lin.MPSolver) =
    MilpSolution(vars.map((id, v) => id -> v.solutionValue()), solver.objective().value())

  private def mkMilpVars(solver: lin.MPSolver, exprs: Seq[LinearExpr]) =
    val res = collection.mutable.Map.empty[String, lin.MPVariable]
    val ints = collection.mutable.Set.empty[String]

    @tailrec def go(remaining: Seq[LinearExpr]): Unit = remaining match
      case Nil                                            => ()
      case LinearExpr.Variable(id, isInt, lb, ub) +: tail =>
        if res.contains(id) then
          val v = res(id)
          if isInt then
            ints += id
            v.setInteger(true)
          if lb.isFinite then v.setLb(lb max v.lb())
          if ub.isFinite then v.setUb(ub min v.ub())
        else if isInt then
          res += id -> solver.makeIntVar(lb, ub, id)
          ints += id
        else res += id -> solver.makeNumVar(lb, ub, id)
        end if
        go(tail)
      case LinearExpr.Sum(a, b) +: tail       => go(a +: b +: tail)
      case LinearExpr.Scaled(_, expr) +: tail => go(expr +: tail)
      case LinearExpr.Negated(expr) +: tail   => go(expr +: tail)
      case _ +: tail                          => go(tail)

    go(exprs)
    res.toMap
  end mkMilpVars

  private def mkMilpConstraint(
      solver: lin.MPSolver,
      vars: Map[String, lin.MPVariable],
      c: Constraint
  ) =
    val (cst, map) = LinearExpr.normalized(c.lhs - c.rhs)
    val constraint = c match
      case _: Constraint.LessThanOrEqual => solver.makeConstraint(Double.NegativeInfinity, -cst)
      case _: Constraint.Equal           => solver.makeConstraint(-cst, -cst)
    for (id, coeff) <- map do constraint.setCoefficient(vars(id), coeff)
  end mkMilpConstraint

  private def mkMilpObjective(
      solver: lin.MPSolver,
      vars: Map[String, lin.MPVariable],
      obj: LinearExpr,
      maximize: Boolean
  ) =
    val (cst, map) = LinearExpr.normalized(obj)
    val objective = solver.objective()
    objective.setOffset(cst)
    for (id, coeff) <- map do objective.setCoefficient(vars(id), coeff)
    if maximize then objective.setMaximization() else objective.setMinimization()
  end mkMilpObjective

  case class MilpSolution(solution: Map[String, Double], objective: Double):
    println(s"[INFO] MILP solution: objective = $objective, #vars = ${solution.size}")
    def apply(id: String): Double = solution(id)

  object toSat:
    extension (expr: LinearExpr)
      def toSat(vars: Map[String, sat.IntVar]): sat.LinearExpr =
        val (cst, map) = LinearExpr.normalized(expr)
        val terms = map.map((id, coeff) => sat.LinearExpr.term(vars(id), coeff.toLong)).toSeq
        if cst != 0.0 then
          sat.LinearExpr.sum((terms :+ sat.LinearExpr.constant(cst.toLong)).toArray)
        else sat.LinearExpr.sum(terms.toArray)

  def solveSat(
      frags: Seq[SatExpr.InSatModel],
      obj: Option[SatExpr.InSatObj],
      maximize: Boolean = false,
      settings: Settings = defaults,
      hints: Map[String, Int] = Map.empty,
      extraParams: sat.SatParameters.Builder => Unit = _ => ()
  ) =
    com.google.ortools.Loader.loadNativeLibraries()
    if settings.extraParams.nonEmpty then
      println(s"[WARN] ignored extra params:\n${settings.extraParams}")

    val solver = sat.CpSolver()
    solver.setLogCallback(LogFile.append)
    solver.getParameters
      .setNumWorkers(settings.numThreads)
      .setMaxTimeInSeconds(settings.timeLimit.toUnit(concurrent.duration.SECONDS))
      .setLogSearchProgress(settings.verbose)
      .setLogToStdout(false)
      .setSymmetryLevel(4)
    extraParams(solver.getParameters)

    val (model = model, bools = bools, ints = ints) = mkModel(frags, obj, maximize, hints)

    val sol = new CPSatSolution:
      override def bool(id: String) = solver.booleanValue(bools(id))
      override def int(id: String) = solver.value(ints(id)).toInt
      override def objective = solver.objectiveValue()
      override def toHints =
        bools.view.mapValues(b => if solver.booleanValue(b) then 1 else 0).toMap
          ++ ints.view.mapValues(solver.value(_).toInt)
      override def allVars = toHints.toSeq.map((s, i) => s -> i.toDouble)

    solver.solve(model) match
      case sat.CpSolverStatus.OPTIMAL  => OptimizationResult.Optimal(sol)
      case sat.CpSolverStatus.FEASIBLE =>
        OptimizationResult.Feasible(sol, solver.bestObjectiveBound)
      case sat.CpSolverStatus.INFEASIBLE => OptimizationResult.Infeasible
      case sat.CpSolverStatus.UNKNOWN    => OptimizationResult.Unknown
      case status                        => OptimizationResult.Error(status.toString())
  end solveSat

  private def mkModel(
      frags: Seq[SatExpr.InSatModel],
      obj: Option[SatExpr.InSatObj],
      maximize: Boolean,
      hints: Map[String, Int]
  ) =
    import scala.jdk.CollectionConverters.*

    val boolVars = collection.mutable.HashMap.empty[String, sat.BoolVar]
    val intVars = collection.mutable.HashMap.empty[String, sat.IntVar]
    val model = sat.CpModel()

    def mkLit(l: SatExpr.Literal) =
      val v = boolVars.getOrElseUpdate(l.id, model.newBoolVar(l.id))
      if l.negated then v.not else v

    def mkSum(sum: SatExpr.Sum) =
      val (w, v) = (sum.x :: sum.xs).unzip
      sat.LinearExpr.weightedSum(v.map(mkLit).toArray, w.map(_.toLong).toArray)

    def mkInt(i: SatExpr.IntExpr) = i match
      case SatExpr.IntExpr.Const(i)        => model.newConstant(i)
      case SatExpr.IntExpr.Var(id, lb, ub) =>
        intVars.getOrElseUpdate(id, model.newIntVar(lb, ub, id))

    frags.foreach:
      case l @ SatExpr.Literal(_, _) => model.addBoolAnd(java.util.List.of(mkLit(l)))
      case SatExpr.XOR(a, b)         => model.addBoolXor(java.util.List.of(mkLit(a), mkLit(b)))
      case SatExpr.AtLeastOne(l, ls) => model.addBoolOr((l :: ls).map(mkLit).asJava)
      case SatExpr.AtMostOne(l, ls)  => model.addAtMostOne((l :: ls).map(mkLit).asJava)
      case SatExpr.ExactlyOne(l, ls) => model.addExactlyOne((l :: ls).map(mkLit).asJava)
      case SatExpr.LinConstraint.EqualTo(s, i)        => model.addEquality(mkSum(s), mkInt(i))
      case SatExpr.LinConstraint.LessThan(s, i)       => model.addLessThan(mkSum(s), mkInt(i))
      case SatExpr.LinConstraint.LessOrEqual(s, i)    => model.addLessOrEqual(mkSum(s), mkInt(i))
      case SatExpr.LinConstraint.GreaterThan(s, i)    => model.addGreaterThan(mkSum(s), mkInt(i))
      case SatExpr.LinConstraint.GreaterOrEqual(s, i) => model.addGreaterOrEqual(mkSum(s), mkInt(i))

    for term <- (obj.map:
        case sum: SatExpr.Sum     => mkSum(sum)
        case lit: SatExpr.Literal => mkLit(lit)
        case int: SatExpr.IntExpr => mkInt(int)
      )
    do
      if maximize then model.maximize(term)
      else model.minimize(term)

    for (id, x) <- hints do
      boolVars.get(id).foreach(model.addHint(_, x != 0))
      intVars.get(id).foreach(model.addHint(_, x))

    (model = model, ints = intVars, bools = boolVars)
  end mkModel

  trait CPSatSolution:
    def bool(id: String): Boolean
    def int(id: String): Int
    def objective: Double
    def allVars: Seq[(String, Double)]
    def toHints: Map[String, Int]

  def filterCPSatLog(s: String) =
    if s.startsWith("[Symmetry]") || s.startsWith("#") then println(s)

  object LogFile:
    import java.nio.file.StandardOpenOption.*
    val dest = PathUtils.parse(sys.env.getOrElse("CP_SAT_LOG", "./cp-sat.log"))
    val handle = java.io.BufferedWriter:
      java.io.OutputStreamWriter:
        os.write.outputStream(dest, openOptions = Seq(CREATE, WRITE, APPEND))
    def append(line: String) =
      handle.write(line)
      handle.newLine()
      handle.flush()
  end LogFile
end ORTools
