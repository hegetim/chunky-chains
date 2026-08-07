package chunkychains
package optimize

import core.SimpleGraph, SimpleGraph.Vertex

object Bucketwidth:
  private def x(i: Int, v: Vertex) = variable.int(s"x${i}_${v.id}") between 0 and 1

  def milp(
      g: SimpleGraph,
      settings: ORTools.Settings = ORTools.defaults,
      solver: ORTools.MilpSolver = ORTools.MilpSolver.`CP-SAT`
  ) =
    val heur = layout.NodeCentroidHillClimbing(g).run()
    val bound = (3 * g.numberOfVertices) / (2 * (g.vertices.map(_.degree).max / 3 + 1))
    val capacity = variable.int("c") between 1 and cMax(g, heur.bw)
    val b1 = g.vertices.map: v =>
      (0 until bound).map(x(_, v)).sumAll === 1
    val b2 = (0 until bound).map: i =>
      g.vertices.map(x(i, _)).sumAll <= capacity
    val yv = g.edges.flatMap: e =>
      val y0 = x(0, g(e.from)) <= x(0, g(e.to)) + x(1, g(e.to))
      val yi = (1 until bound - 1).map: j =>
        x(j, g(e.from)) <= x(j - 1, g(e.to)) + x(j, g(e.to)) + x(j + 1, g(e.to))
      val yb = x(bound - 1, g(e.from)) <= x(bound - 2, g(e.to)) + x(bound - 1, g(e.to))
      y0 +: yi :+ yb

    val hints = mipStart(g, heur.order, heur.bw, bound)
    os.write.over(os.pwd / "bucketwidth.lp", LPFormat(capacity, b1 ++ b2 ++ yv))
    ORTools
      .solveMilp(capacity, b1 ++ b2 ++ yv, settings = settings, use = solver, hints = hints)
      .map(res => GurobiSolution.xVars2cg(g, res.solution.toSeq))
  end milp

  private def cMax(g: SimpleGraph, bw: Int) =
    (g.numberOfVertices + 1) / 2 `min` bw

  private def mipStart(g: SimpleGraph, order: IndexedSeq[Int], bw: Int, lambda: Int) =
    val occ = layout.OrderedCC(g, bw, order)
    assert(
      occ.objVal.toInt == g.numberOfEdges,
      s"occ.obj=${occ.objVal} for m=${g.numberOfEdges} bw=$bw"
    )
    val buckets = layout.OrderedCC.mkBuckets(order, occ.binSizes)
    val xHints = for v <- g.vertices; i <- 0 until lambda
    yield s"x${i}_${v.id}" -> (if buckets(v.id) == i then 1.0 else 0.0)
    (xHints :+ ("c" -> bw.toDouble)).toMap
  end mipStart
end Bucketwidth
