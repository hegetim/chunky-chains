package chunkychains
package optimize

import core.SimpleGraph, SimpleGraph.Vertex
import com.google.ortools.sat

object Bucketwidth:
  private def x(i: Int, v: Vertex) = variable.int(s"x${i}_${v.id}") between 0 and 1

  def milp(
      g: SimpleGraph,
      settings: ORTools.Settings = ORTools.defaults,
      solver: ORTools.MilpSolver = ORTools.MilpSolver.`CP-SAT`
  ) =
    val heur = layout.NodeCentroidHillClimbing(g).run()
    val cMin = g.vertices.map(_.degree).max / 3 + 1
    val bound = (3 * g.numberOfVertices) / (2 * cMin)
    val capacity = variable.int("c") between cMin and cMax(g, heur.bw)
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

  def binSearchSat(g: SimpleGraph) =
    import sat.LinearExpr.sum
    com.google.ortools.Loader.loadNativeLibraries()

    def x(i: Int, v: Vertex) = s"x${i}_${v.id}"

    val cMin = g.vertices.map(_.degree).max / 3 + 1
    val cMax = (g.numberOfVertices + 1) / 2 `min` layout.NodeCentroidHillClimbing(g).run().bw

    println(s"[INFO] bin search between $cMin and $cMax")

    binSearch[sat.CpSolver](cMin, cMax): capacity =>
      val model = sat.CpModel()
      val bound = (3 * g.numberOfVertices) / (2 * capacity)
      val xs =
        (for v <- g.vertices; i <- 0 until bound yield (i, v) -> model.newBoolVar(x(i, v))).toMap
      for v <- g.vertices do model.addEquality(sum((0 until bound).map(xs(_, v)).toArray), 1)
      for i <- 0 until bound do
        model.addLessOrEqual(sum(g.vertices.map(xs(i, _)).toArray), capacity)
      for e <- g.edges do
        model.addBoolOr:
          Array(xs(0, g(e.to)), xs(1, g(e.to)), xs(0, g(e.from)).not)
        for j <- 1 until bound - 1 do
          model.addBoolOr:
            Array(xs(j - 1, g(e.to)), xs(j, g(e.to)), xs(j + 1, g(e.to)), xs(j, g(e.from)).not)
        model.addBoolOr:
          Array(xs(bound - 2, g(e.to)), xs(bound - 1, g(e.to)), xs(bound - 1, g(e.from)).not)
      println(s"[INFO] model created.  Trying capacity $capacity...")
      ORTools.solveCpSat(model)
  end binSearchSat

  def maxSat(g: SimpleGraph) =
    import sat.LinearExpr.sum
    com.google.ortools.Loader.loadNativeLibraries()

    def x(i: Int, v: Vertex) = s"x${i}_${v.id}"

    val cMin = g.vertices.map(_.degree).max / 3 + 1
    val cMax = (g.numberOfVertices + 1) / 2 `min` layout.NodeCentroidHillClimbing(g).run().bw

    println(s"[INFO] bin search between $cMin and $cMax")

    val model = sat.CpModel()
    val bound = (3 * g.numberOfVertices) / (2 * cMin)
    val capacity = model.newIntVar(cMin, cMax, "c")
    val xs =
      (for v <- g.vertices; i <- 0 until bound yield (i, v) -> model.newBoolVar(x(i, v))).toMap
    for v <- g.vertices do model.addEquality(sum((0 until bound).map(xs(_, v)).toArray), 1)
    for i <- 0 until bound do model.addLessOrEqual(sum(g.vertices.map(xs(i, _)).toArray), capacity)
    for e <- g.edges do
      model.addBoolOr:
        Array(xs(0, g(e.to)), xs(1, g(e.to)), xs(0, g(e.from)).not)
      for j <- 1 until bound - 1 do
        model.addBoolOr:
          Array(xs(j - 1, g(e.to)), xs(j, g(e.to)), xs(j + 1, g(e.to)), xs(j, g(e.from)).not)
      model.addBoolOr:
        Array(xs(bound - 2, g(e.to)), xs(bound - 1, g(e.to)), xs(bound - 1, g(e.from)).not)

    model.minimize(capacity)
    ORTools.solveCpSat(model)
  end maxSat
end Bucketwidth
