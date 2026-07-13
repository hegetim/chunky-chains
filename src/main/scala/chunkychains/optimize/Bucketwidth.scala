package chunkychains
package optimize

import core.SimpleGraph, SimpleGraph.Vertex

object Bucketwidth:
  private def x(i: Int, v: Vertex) = variable.int(s"x${i}_${v.id}") between 0 and 1

  def milp(g: SimpleGraph, solver: ORTools.MilpSolver = ORTools.MilpSolver.`CP-SAT`) =
    val bound = (3 * g.numberOfVertices) / (2 * (g.vertices.map(_.degree).max / 3 + 1))
    val capacity = variable.int("c") between 1 and layout.PerfectChain.cMax(g)
    val b1 = g.vertices.map: v =>
      (0 until bound).map(x(_, v)).fold(LinearExpr(0.0))(_ + _) === LinearExpr(1.0)
    val b2 = (0 until bound).map: i =>
      g.vertices.map(x(i, _)).fold(LinearExpr(0.0))(_ + _) <= capacity
    val yv = g.edges.flatMap: e =>
      val y0 = x(0, g(e.from)) <= x(0, g(e.to)) + x(1, g(e.to))
      val yi = (1 until bound - 1).map: j =>
        x(j, g(e.from)) <= x(j - 1, g(e.to)) + x(j, g(e.to)) + x(j + 1, g(e.to))
      val yb = x(bound - 1, g(e.from)) <= x(bound - 2, g(e.to)) + x(bound - 1, g(e.to))
      y0 +: yi :+ yb

    for sol <- ORTools.solveMilp(capacity, b1 ++ b2 ++ yv, use = solver)
    yield GurobiSolution.xVars2cg(g, sol.solution.toSeq)
  end milp
end Bucketwidth
