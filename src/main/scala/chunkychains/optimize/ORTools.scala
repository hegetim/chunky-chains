package chunkychains.optimize

import com.google.ortools.linearsolver as lin
import com.google.ortools.sat
import annotation.tailrec
import concurrent.duration.Duration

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
        OptimizationResult.Optimal:
          MilpSolution(vars.map((id, v) => id -> v.solutionValue()), solver.objective().value())
      case lin.MPSolver.ResultStatus.FEASIBLE =>
        OptimizationResult.Feasible:
          MilpSolution(vars.map((id, v) => id -> v.solutionValue()), solver.objective().value())
      case status => OptimizationResult.Error(status.toString)
    end match
  end solveMilp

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

  def solveCpSat(model: sat.CpModel) =
    com.google.ortools.Loader.loadNativeLibraries()
    val solver = new sat.CpSolver()
    solver.getParameters.setLogSearchProgress(true)
    solver.getParameters.setLogToStdout(true)
    val status = solver.solve(model)
    status match
      case sat.CpSolverStatus.OPTIMAL | sat.CpSolverStatus.FEASIBLE =>
        Some(solver)
      case _ =>
        println(s"[WARN] No feasible solution found: $status")
        None
  end solveCpSat
end ORTools
