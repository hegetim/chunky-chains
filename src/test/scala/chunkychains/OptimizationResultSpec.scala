// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains

import chunkychains.optimize.{OptimizationResult, ORTools, variable}
import org.scalatest.flatspec.AnyFlatSpec
import org.scalatest.matchers.should.Matchers
import scala.concurrent.duration.*

class OptimizationResultSpec extends AnyFlatSpec with Matchers:
  "OptimizationResult.Infeasible" should "behave like a failed result" in:
    val result: OptimizationResult[Int] = OptimizationResult.Infeasible
    result.map(_ + 1) shouldBe OptimizationResult.Infeasible
    result.asOption shouldBe None
    result.fold(identity)(_.toString) shouldBe "INFEASIBLE"
    result.status shouldBe "INFEASIBLE"
    intercept[RuntimeException](result.getOrElseError).getMessage shouldBe "INFEASIBLE"

  "OptimizationResult.Unknown" should "behave like a failed result without implying a timeout" in:
    val result: OptimizationResult[Int] = OptimizationResult.Unknown
    result.map(_ + 1) shouldBe OptimizationResult.Unknown
    result.asOption shouldBe None
    result.fold(identity)(_.toString) shouldBe "UNKNOWN"
    result.status shouldBe "UNKNOWN"
    intercept[RuntimeException](result.getOrElseError).getMessage shouldBe "UNKNOWN"

  it should "be returned by CP-SAT when the solver stops without a result" in:
    val settings = ORTools.defaults.copy(numThreads = 1, timeLimit = Duration.Zero, verbose = false)
    val x = variable.bin("x")
    ORTools.solveSat(Seq(x), None, settings = settings) shouldBe OptimizationResult.Unknown

  "OptimizationResult.Infeasible" should "be returned by SAT and MILP solvers for infeasible models" in:
    val settings = ORTools.defaults.copy(numThreads = 1, timeLimit = 10.seconds, verbose = false)
    val x = variable.bin("x")
    ORTools.solveSat(Seq(x, !x), None, settings = settings) shouldBe OptimizationResult.Infeasible
    val y = variable.int("y") between 0 and 1
    ORTools.solveMilp(
      y,
      Seq(y === 0, y === 1),
      settings = settings
    ) shouldBe OptimizationResult.Infeasible
end OptimizationResultSpec
