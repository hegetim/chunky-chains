// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package optimize

import core.{ClusterGraph, SimpleGraph}, SimpleGraph.{Vertex, Edge}
import SatSyntax.*

object Bucketwidth:
  private def x(i: Int, v: Vertex): LinearExpr = variable.int(s"x${i}_${v.id}") between 0 and 1
  def milp(
      g: SimpleGraph,
      settings: ORTools.Settings = ORTools.defaults,
      solver: ORTools.MilpSolver = ORTools.MilpSolver.`CP-SAT`
  ): OptimizationResult[(cg: ClusterGraph, c: Int)] =
    g.assertNonEmpty
    if g.numberOfEdges == 0 then return OptimizationResult.Optimal(edgelessArrangement(g))
    val heur = layout.NodeCentroidHillClimbing.runDisconnected(g)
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

    val ms = mipStart(g, heur.order, heur.bw, bound)
    ORTools
      .solveMilp(capacity, b1 ++ b2 ++ yv, settings = settings, use = solver, hints = ms)
      .map(res => GurobiSolution.xVars2cg(g, res.solution.toSeq))
  end milp

  private def edgelessArrangement(g: SimpleGraph) =
    (cg = ClusterGraph(g, (0 until g.numberOfVertices).toIndexedSeq), c = 1)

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

  /** Track proven bounds separately: an unknown result is not proof of infeasibility. */
  private[chunkychains] def searchCapacities(
      lower: Int,
      upper: Int
  )(
      solve: Int => OptimizationResult[(cg: ClusterGraph, c: Int)]
  )(
      fallback: => (cg: ClusterGraph, c: Int)
  ): OptimizationResult[(cg: ClusterGraph, c: Int)] =
    var provenLower = lower
    var unknownSeen = false
    var failure: Option[String] = None
    val (_, found) = binSearch(lower, upper): capacity =>
      if failure.nonEmpty then None
      else
        solve(capacity) match
          case OptimizationResult.Optimal(result)     => Some(result)
          case OptimizationResult.Feasible(result, _) => Some(result)
          case OptimizationResult.Infeasible          =>
            provenLower = math.max(provenLower, capacity + 1)
            None
          case OptimizationResult.Unknown =>
            unknownSeen = true
            None
          case OptimizationResult.Error(message) =>
            failure = Some(message)
            None
    failure match
      case Some(message) => OptimizationResult.Error(message)
      case None          =>
        val best = found.orElse(Option.when(unknownSeen)(fallback))
        best match
          case None => OptimizationResult.Error("No solution found at the proven upper bound")
          case Some(result) if provenLower > result.c =>
            OptimizationResult.Error("Infeasibility result contradicts the feasible upper bound")
          case Some(result) if unknownSeen =>
            OptimizationResult.Feasible(result, provenLower.toDouble)
          case Some(result) => OptimizationResult.Optimal(result)
    end match
  end searchCapacities

  /** Exact SAT search. A feasible result is retained if a solver call returns UNKNOWN. */
  def solveBinSearchSat(
      g: SimpleGraph,
      settings: ORTools.Settings = ORTools.defaults
  ): OptimizationResult[(cg: ClusterGraph, c: Int)] =
    g.assertNonEmpty
    if g.numberOfEdges == 0 then return OptimizationResult.Optimal(edgelessArrangement(g))
    def x(i: Int, v: Vertex) = variable.bin(s"x${i}_${v.id}")
    val heuristic = layout.NodeCentroidHillClimbing.runDisconnected(g)
    val upper = ((g.numberOfVertices + 1) / 2) min heuristic.bw
    val lower = g.vertices.map(_.degree).max / 3 + 1
    searchCapacities(lower, upper)(capacity =>
      val frags = collection.mutable.ArrayBuffer.empty[SatExpr.InSatModel]
      val bound = (3 * g.numberOfVertices) / (2 * capacity)
      for v <- g.vertices do frags += (0 until bound).map(x(_, v)).exactlyOne
      for i <- 0 until bound do frags += g.vertices.map(x(i, _)).sumAll <= capacity
      for e <- g.edges do
        frags += !x(0, g(e.from)) | x(0, g(e.to)) | x(1, g(e.to))
          += !x(bound - 1, g(e.from)) | x(bound - 2, g(e.to)) | x(bound - 1, g(e.to))
        for j <- 1 until bound - 1 do
          frags += !x(j, g(e.from)) | x(j - 1, g(e.to)) | x(j, g(e.to)) | x(j + 1, g(e.to))
      println(s"[INFO] Testing bucket capacity $capacity")
      ORTools
        .solveSat(frags.toSeq, None, settings = settings)
        .map(res => GurobiSolution.xVars2cg(g, res.allVars))
    ):
      val (binSizes = sizes) = layout.OrderedCC(g, upper, heuristic.order)
      val buckets = layout.OrderedCC.mkBuckets(heuristic.order, sizes)
      val cg = ClusterGraph.fromBuckets(g, buckets.wrap)
      assert(!cg.hasLongEdges, "heuristic bucketwidth bound has long edges")
      (cg = cg, c = sizes.max)
  end solveBinSearchSat

  /** Compatibility helper: return a result only when minimality was proven. */
  def binSearchSat(
      g: SimpleGraph,
      settings: ORTools.Settings = ORTools.defaults
  ): Option[(cg: ClusterGraph, c: Int)] = solveBinSearchSat(g, settings) match
    case OptimizationResult.Optimal(result) => Some(result)
    case _                                  => None

  def maxSat(
      g: SimpleGraph,
      settings: ORTools.Settings = ORTools.defaults
  ): OptimizationResult[(cg: ClusterGraph, c: Int)] =
    g.assertNonEmpty
    if g.numberOfEdges == 0 then return OptimizationResult.Optimal(edgelessArrangement(g))
    def x(i: Int, v: Vertex) = variable.bin(s"x${i}_${v.id}")

    val heur = layout.NodeCentroidHillClimbing.runDisconnected(g)
    val cMin = g.vertices.map(_.degree).max / 3 + 1
    val cMax = (g.numberOfVertices + 1) / 2 `min` heur.bw

    val bound = (3 * g.numberOfVertices) / (2 * cMin)
    val capacity = variable.satInt("c") between cMin and cMax
    val frags = collection.mutable.ArrayBuffer.empty[SatExpr.InSatModel]
    for v <- g.vertices do frags += (0 until bound).map(x(_, v)).exactlyOne
    for i <- 0 until bound do frags += g.vertices.map(x(i, _)).sumAll <= capacity
    for e <- g.edges do
      frags += !x(0, g(e.from)) | x(0, g(e.to)) | x(1, g(e.to))
        += !x(bound - 1, g(e.from)) | x(bound - 2, g(e.to)) | x(bound - 1, g(e.to))
      for j <- 1 until bound - 1 do
        frags += !x(j, g(e.from)) | x(j - 1, g(e.to)) | x(j, g(e.to)) | x(j + 1, g(e.to))
    end for

    val hints = hintBuilder
    val buckets =
      layout.OrderedCC.mkBuckets(heur.order, layout.OrderedCC(g, heur.bw, heur.order).binSizes)
    for v <- g.vertices; i <- 0 until bound do hints(x(i, v)) = buckets(v.id) == i
    hints(capacity) = heur.bw

    for res <- ORTools.solveSat(frags.toSeq, Some(capacity), maximize = false, settings, hints.mk)
    yield GurobiSolution.xVars2cg(g, res.allVars)
  end maxSat

  def maxInner(g: ClusterGraph, capacity: Int, dense: Boolean, settings: ORTools.Settings) =
    for cid <- 0 until g.numberOfClusters do
      val size = g.verticesInCluster(cid).length
      require(size <= capacity, s"overfull cluster: $cid (size $size)")

    def x(i: Int, v: Vertex) = variable.bin(s"x${i}_${v.id}")
    def y(i: Int, e: Edge) = variable.bin(s"y${i}_${e.from}_${e.to}")

    val bound =
      if dense then (g.numberOfVertices + capacity - 1) / capacity
      else (3 * g.numberOfVertices) / (2 * capacity)
    val frags = collection.mutable.ArrayBuffer.empty[SatExpr.InSatModel]
    for v <- g.vertices do frags += (0 until bound).map(x(_, v)).exactlyOne
    for i <- 0 until bound do frags += g.vertices.map(x(i, _)).sumAll <= capacity
    for e <- g.edges do
      frags += !x(0, g(e.from)) | x(0, g(e.to)) | x(1, g(e.to))
        += !x(bound - 1, g(e.from)) | x(bound - 2, g(e.to)) | x(bound - 1, g(e.to))
      for j <- 1 until bound - 1 do
        frags += !x(j, g(e.from)) | x(j - 1, g(e.to)) | x(j, g(e.to)) | x(j + 1, g(e.to))
      for i <- 0 until bound do frags += !y(i, e) | x(i, g(e.from)) += !y(i, e) | x(i, g(e.to))
    end for
    val obj = (for e <- g.edges; i <- 0 until bound yield y(i, e)).sumAll

    val hints = hintBuilder
    for v <- g.vertices; i <- 0 until bound do hints(x(i, v)) = g.cluster(v.id) == i
    for e <- g.edges; i <- 0 until bound do
      hints(y(i, e)) = g.cluster(e.from) == i && g.cluster(e.to) == i

    for res <- ORTools.solveSat(frags.toSeq, Some(obj), maximize = true, settings, hints.mk)
    yield GurobiSolution.xVars2cg(g.asSimple, res.allVars)
  end maxInner

  def binSearchMaxInner(
      g: ClusterGraph,
      capacity: Int,
      settings: ORTools.Settings = ORTools.defaults
  ) =
    for cid <- 0 until g.numberOfClusters do
      val size = g.verticesInCluster(cid).length
      require(size <= capacity, s"overfull cluster: $cid (size $size)")

    def x(i: Int, v: Vertex) = variable.bin(s"x${i}_${v.id}")
    def y(i: Int, e: Edge) = variable.bin(s"y${i}_${e.from}_${e.to}")

    println(s"[INFO] bin search between ${g.edgeRating.intra} and ${g.numberOfEdges}")

    val bound = (3 * g.numberOfVertices) / (2 * capacity)
    val frags = collection.mutable.ArrayBuffer.empty[SatExpr.InSatModel]
    for v <- g.vertices do frags += (0 until bound).map(x(_, v)).exactlyOne
    for i <- 0 until bound do frags += g.vertices.map(x(i, _)).sumAll <= capacity
    for e <- g.edges do
      frags += !x(0, g(e.from)) | x(0, g(e.to)) | x(1, g(e.to))
        += !x(bound - 1, g(e.from)) | x(bound - 2, g(e.to)) | x(bound - 1, g(e.to))
      for j <- 1 until bound - 1 do
        frags += !x(j, g(e.from)) | x(j - 1, g(e.to)) | x(j, g(e.to)) | x(j + 1, g(e.to))
      for i <- 0 until bound do frags += !y(i, e) | x(i, g(e.from)) += !y(i, e) | x(i, g(e.to))
    end for
    val baseFrags = frags.toSeq
    val obj = (for e <- g.edges; i <- 0 until bound yield y(i, e)).sumAll

    val (_, result) = binSearchMax(g.edgeRating.intra, g.numberOfEdges): intra =>
      val model = (obj == intra) +: baseFrags
      println(s"[INFO] model created.  Trying $intra intra edges...")
      (for res <- ORTools.solveSat(model, None, settings = settings)
      yield GurobiSolution.xVars2cg(g.asSimple, res.allVars)).asOption

    result
  end binSearchMaxInner
end Bucketwidth
