package chunkychains
package optimize

import core.SimpleGraph, SimpleGraph.{Vertex, Edge}

object BucketIntegrity:
  private def x(i: Int, v: Vertex) = variable.int(s"x${i}_${v.id}") between 0 and 1
  private def yj(j: Int, e: Edge) = variable.int(s"y${j}_${e.from}_${e.to}") between 0 and 1

  def milp(g: SimpleGraph, capacity: Int, solver: ORTools.MilpSolver = ORTools.MilpSolver.SCIP) =
    val bound = (3 * g.numberOfVertices) / (2 * capacity)
    val b1 = g.vertices.map: v =>
      (0 until bound).map(x(_, v)).fold(LinearExpr(0.0))(_ + _) === LinearExpr(1.0)
    val b2 = (0 until bound).map: i =>
      g.vertices.map(x(i, _)).fold(LinearExpr(0.0))(_ + _) <= LinearExpr(capacity)
    val yu = for e <- g.edges; j <- 0 until bound yield yj(j, e) <= x(j, g(e.from))
    val yv = g.edges.flatMap: e =>
      val y0 = yj(0, e) <= x(0, g(e.to)) + x(1, g(e.to))
      val yi = (1 until bound - 1).map: j =>
        yj(j, e) <= x(j - 1, g(e.to)) + x(j, g(e.to)) + x(j + 1, g(e.to))
      val yb = yj(bound - 1, e) <= x(bound - 2, g(e.to)) + x(bound - 1, g(e.to))
      y0 +: yi :+ yb
    val obj = (for e <- g.edges; i <- 0 until bound yield yj(i, e)).fold(LinearExpr(0.0))(_ + _)

    for sol <- ORTools.solveMilp(obj, b1 ++ b2 ++ yu ++ yv, maximize = true, use = solver)
    yield GurobiSolution.xVars2cg(g, sol.solution.toSeq).cg
  end milp
end BucketIntegrity
