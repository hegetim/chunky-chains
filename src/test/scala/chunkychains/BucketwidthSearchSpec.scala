// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.io.DrawingPipeline
import chunkychains.optimize.{Bucketwidth, OptimizationResult}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers

class BucketwidthSearchSpec extends AnyFlatSpec with Matchers:
  private val graph =
    val b = SimpleGraph.GraphBuffer.reserve(4)
    for v <- 0 until 3 do b.addEdge(v, v + 1)
    b.mkGraph
  private val initial = (cg = ClusterGraph(graph, IndexedSeq(0, 0, 1, 1)), c = 2)
  private val widthOne = (cg = ClusterGraph(graph, IndexedSeq(0, 1, 2, 3)), c = 1)

  "SAT bucketwidth search" should "keep a feasible bound without claiming optimality on UNKNOWN" in:
    Bucketwidth.searchCapacities(1, 2)(_ => OptimizationResult.Unknown)(initial) match
      case OptimizationResult.Feasible(solution, lower) =>
        solution.c shouldBe 2
        lower shouldBe 1.0
      case other => fail(s"Expected an unproven feasible solution, got $other")

  it should "prove the optimum after infeasibility or a better feasible solution" in:
    Bucketwidth.searchCapacities(1, 2)(c =>
      if c == 1 then OptimizationResult.Infeasible else OptimizationResult.Optimal(initial)
    )(fail("fallback should not be constructed")) match
      case OptimizationResult.Optimal(solution) => solution.c shouldBe 2
      case other                                => fail(s"Expected an optimum, got $other")
    Bucketwidth.searchCapacities(1, 2)(_ => OptimizationResult.Feasible(widthOne, 0))(initial) match
      case OptimizationResult.Optimal(solution) => solution.c shouldBe 1
      case other                                => fail(s"Expected an optimum, got $other")

  it should "report model errors rather than treating them as infeasibility" in:
    Bucketwidth.searchCapacities(1, 2)(_ => OptimizationResult.Error("MODEL_INVALID"))(
      initial
    ) shouldBe
      OptimizationResult.Error("MODEL_INVALID")

  it should "propagate unrecognized error text instead of treating it as a solver status" in:
    Bucketwidth.searchCapacities(1, 2)(_ => OptimizationResult.Error("UNKNOWN"))(initial) shouldBe
      OptimizationResult.Error("UNKNOWN")

  it should "use the fallback when no SAT call found a solution, even if some proved infeasible" in:
    Bucketwidth.searchCapacities(1, 2)(c =>
      if c == 1 then OptimizationResult.Infeasible else OptimizationResult.Unknown
    )(initial) match
      case OptimizationResult.Feasible(solution, lower) =>
        solution.c shouldBe 2
        lower shouldBe 2.0
      case other => fail(s"Expected a feasible fallback, got $other")

  it should "continue after UNKNOWN without treating it as a proven lower bound" in:
    Bucketwidth.searchCapacities(1, 2)(c =>
      if c == 1 then OptimizationResult.Unknown else OptimizationResult.Optimal(initial)
    )(fail("fallback should not be constructed")) match
      case OptimizationResult.Feasible(solution, lower) =>
        solution.c shouldBe 2
        lower shouldBe 1.0
      case other => fail(s"Expected an unproven feasible solution, got $other")

  "The ordered heuristic" should "return an arrangement without long edges" in:
    val result = DrawingPipeline.heuristicWidth(graph)
    result.cg.hasLongEdges shouldBe false
    result.c shouldBe 1
end BucketwidthSearchSpec
