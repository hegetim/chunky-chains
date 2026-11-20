// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package optimize

import core.{ClusterGraph, SimpleGraph}, SimpleGraph.{Vertex, Edge}
import com.google.ortools.sat as or

object BucketIntegrity:
  def milp(g: SimpleGraph, capacity: Int, solver: ORTools.MilpSolver = ORTools.MilpSolver.SCIP) =
    def x(i: Int, v: Vertex) = variable.int(s"x${i}_${v.id}") between 0 and 1
    def yj(j: Int, e: Edge) = variable.int(s"y${j}_${e.from}_${e.to}") between 0 and 1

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

  def bucketBound(n: Int, capacity: Int, dense: Boolean): Int =
    if dense || n <= 2 * capacity then (n + capacity - 1) / capacity
    else (3 * n) / (2 * capacity)

  /** Trivial optimum for edgeless graphs or capacities allowing at most two buckets. */
  def trivialArrangement(g: SimpleGraph, capacity: Int): Option[ClusterGraph] =
    g.assertNonEmpty
    require(capacity > 0, "capacity must be positive")
    Option.when(g.numberOfEdges == 0 || 2 * capacity >= g.numberOfVertices):
      ClusterGraph(g, (0 until g.numberOfVertices).map(_ / capacity))

  def validSatHint(g: SimpleGraph, capacity: Int, dense: Boolean, cg: ClusterGraph): Boolean =
    val bound = bucketBound(g.numberOfVertices, capacity, dense)
    cg.asSimple == g && cg.mapping.size == g.numberOfVertices &&
    cg.mapping.forall(i => i >= 0 && i < bound) &&
    (0 until cg.numberOfClusters).forall(i => cg.verticesInCluster(i).size <= capacity)

  def sat(
      g: SimpleGraph,
      capacity: Int,
      dense: Boolean,
      settings: ORTools.Settings,
      initial: Option[ClusterGraph] = None
  ): OptimizationResult[ClusterGraph] =
    g.assertNonEmpty
    require(capacity > 0, "capacity must be positive")
    trivialArrangement(g, capacity) match
      case Some(cg) => return OptimizationResult.Optimal(cg)
      case None     => ()

    def x(i: Int, v: Vertex) = variable.bin(s"x${i}_${v.id}")
    def y(j: Int, e: Edge) = variable.bin(s"y${j}_${e.from}_${e.to}")

    val bound = bucketBound(g.numberOfVertices, capacity, dense)
    val frags = collection.mutable.ArrayBuffer.empty[SatExpr.InSatModel]
    for v <- g.vertices do frags += (0 until bound).map(x(_, v)).exactlyOne
    for i <- 0 until bound do frags += g.vertices.map(x(i, _)).sumAll <= capacity
    for e <- g.edges; j <- 0 until bound do frags += !y(j, e) | x(j, g(e.from))
    for e <- g.edges do
      frags += !y(0, e) | x(0, g(e.to)) | x(1, g(e.to))
      for j <- 1 until bound - 1 do
        frags += !y(j, e) | x(j - 1, g(e.to)) | x(j, g(e.to)) | x(j + 1, g(e.to))
      frags += !y(bound - 1, e) | x(bound - 2, g(e.to)) | x(bound - 1, g(e.to))
    val obj = (for e <- g.edges; i <- 0 until bound yield y(i, e)).sumAll

    val hints = SatSyntax.hintBuilder
    for cg <- initial if validSatHint(g, capacity, dense, cg) do
      for v <- g.vertices; i <- 0 until bound do hints(x(i, v)) = cg.cluster(v.id) == i
      for e <- g.edges; i <- 0 until bound do
        hints(y(i, e)) = cg.cluster(e.from) == i && cg.isShortEdge(e)

    ORTools
      .solveSat(frags.toSeq, Some(obj), maximize = true, settings, hints.mk)
      .map(res => GurobiSolution.xVars2cg(g, res.allVars).cg)
  end sat

  def cp(g: SimpleGraph, capacity: Int) =
    import or.LinearExpr.{term, sum}
    com.google.ortools.Loader.loadNativeLibraries()

    val maxIdx = (3 * g.numberOfVertices) / 2
    val maxK = (3 * g.numberOfVertices) / (2 * capacity)
    val model = new or.CpModel()
    val c = or.ConstantExpression(capacity)

    val ints = collection.mutable.Map.empty[String, or.IntVar]
    val bools = collection.mutable.Map.empty[String, or.BoolVar]

    for v <- g.vertices do
      ints += s"w_${v.id}" -> model.newIntVar(0, maxIdx, s"w_${v.id}")
      ints += s"x_${v.id}" -> model.newIntVar(0, maxK, s"x_${v.id}")
    for e <- g.edges do bools += s"z_${e.from}_${e.to}" -> model.newBoolVar(s"z_${e.from}_${e.to}")

    model.addAllDifferent(g.vertices.map[or.LinearArgument](v => ints(s"w_${v.id}")).toArray)
    for v <- g.vertices do model.addDivisionEquality(ints(s"x_${v.id}"), ints(s"w_${v.id}"), c)
    for e <- g.edges do
      val from = ints(s"x_${e.from}")
      val to = ints(s"x_${e.to}")
      val z = bools(s"z_${e.from}_${e.to}")
      model.addLessOrEqual(sum(Array(term(from, 1), term(to, -1))), 1).onlyEnforceIf(z)
      model.addLessOrEqual(sum(Array(term(to, 1), term(from, -1))), 1).onlyEnforceIf(z)

    model.maximize(sum(g.edges.map(e => bools(s"z_${e.from}_${e.to}")).toArray))
    val solver = new or.CpSolver()
    solver.getParameters.setLogSearchProgress(true)
    solver.getParameters.setLogToStdout(true)
    val status = solver.solve(model)
    println(s"[INFO] $status CPSAT solution: ${solver.objectiveValue()} edges preserved")
  end cp

end BucketIntegrity
