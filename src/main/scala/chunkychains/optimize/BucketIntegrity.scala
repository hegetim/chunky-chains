package chunkychains
package optimize

import core.SimpleGraph, SimpleGraph.{Vertex, Edge}
import com.google.ortools.sat

object BucketIntegrity:
  private def x(i: Int, v: Vertex) = variable.int(s"x${i}_${v.id}") between 0 and 1
  private def yj(j: Int, e: Edge) = variable.int(s"y${j}_${e.from}_${e.to}") between 0 and 1

  def milp(g: SimpleGraph, capacity: Int, solver: ORTools.MilpSolver = ORTools.MilpSolver.SCIP) =
    val bound = (3 * g.numberOfVertices) / (2 * capacity)
    val b1 = g.vertices.map: v =>
      (0 until bound).map(x(_, v)).sumAll === 1
    val b2 = (0 until bound).map: i =>
      g.vertices.map(x(i, _)).sumAll <= capacity
    val yu = for e <- g.edges; j <- 0 until bound yield yj(j, e) <= x(j, g(e.from))
    val yv = g.edges.flatMap: e =>
      val y0 = yj(0, e) <= x(0, g(e.to)) + x(1, g(e.to))
      val yi = (1 until bound - 1).map: j =>
        yj(j, e) <= x(j - 1, g(e.to)) + x(j, g(e.to)) + x(j + 1, g(e.to))
      val yb = yj(bound - 1, e) <= x(bound - 2, g(e.to)) + x(bound - 1, g(e.to))
      y0 +: yi :+ yb
    val obj = (for e <- g.edges; i <- 0 until bound yield yj(i, e)).sumAll

    ORTools
      .solveMilp(obj, b1 ++ b2 ++ yu ++ yv, maximize = true, use = solver)
      .map(res => GurobiSolution.xVars2cg(g, res.solution.toSeq).cg)
  end milp

  def cpsat(g: SimpleGraph, capacity: Int) =
    import sat.LinearExpr.{term, sum}
    com.google.ortools.Loader.loadNativeLibraries()

    val maxIdx = (3 * g.numberOfVertices) / 2
    val maxK = (3 * g.numberOfVertices) / (2 * capacity)
    val model = new sat.CpModel()
    val c = sat.ConstantExpression(capacity)

    val ints = collection.mutable.Map.empty[String, sat.IntVar]
    val bools = collection.mutable.Map.empty[String, sat.BoolVar]

    for v <- g.vertices do
      ints += s"w_${v.id}" -> model.newIntVar(0, maxIdx, s"w_${v.id}")
      ints += s"x_${v.id}" -> model.newIntVar(0, maxK, s"x_${v.id}")
    for e <- g.edges do bools += s"z_${e.from}_${e.to}" -> model.newBoolVar(s"z_${e.from}_${e.to}")

    model.addAllDifferent(g.vertices.map[sat.LinearArgument](v => ints(s"w_${v.id}")).toArray)
    for v <- g.vertices do model.addDivisionEquality(ints(s"x_${v.id}"), ints(s"w_${v.id}"), c)
    for e <- g.edges do
      val from = ints(s"x_${e.from}")
      val to = ints(s"x_${e.to}")
      val z = bools(s"z_${e.from}_${e.to}")
      model.addLessOrEqual(sum(Array(term(from, 1), term(to, -1))), 1).onlyEnforceIf(z)
      model.addLessOrEqual(sum(Array(term(to, 1), term(from, -1))), 1).onlyEnforceIf(z)

    model.maximize(sum(g.edges.map(e => bools(s"z_${e.from}_${e.to}")).toArray))
    val solver = new sat.CpSolver()
    solver.getParameters.setLogSearchProgress(true)
    solver.getParameters.setLogToStdout(true)
    val status = solver.solve(model)
    println(s"[INFO] $status CPSAT solution: ${solver.objectiveValue()} edges preserved")
  end cpsat

end BucketIntegrity
