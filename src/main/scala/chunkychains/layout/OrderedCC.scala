// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import org.apache.commons.math3.stat.correlation.Covariance
import org.apache.commons.math3.linear.*

import collection.immutable.ArraySeq
import collection.mutable

import core.{SimpleGraph, ClusterGraph}, SimpleGraph.*, MatrixTools.*

object OrderedCC:
  def apply(g: SimpleGraph, c: Int, vs: IndexedSeq[Int]) =
    val M = AdjacencyMatrix(g)
    val S = Array.fill(g.numberOfVertices, c)(0.0) // weighted #short-edges
    val B = Array.fill(g.numberOfVertices, c)(-1) // back links
    val l = (g.numberOfEdges + 2.0) / (g.numberOfEdges + 1.0)
    for i <- 0 until g.numberOfVertices do
      var mu0 = 0.0 // weighted number of intra-cluster edges
      for t <- 0 until c if i - t >= 0 do
        mu0 = mu0 + l * (
          for j <- i - t + 1 to i if M(vs(i - t), vs(j)) yield 1
        ).sum
        var (best, link) = (mu0, -1)
        var mu1 = 0.0 // number of length-1-edges
        for s <- 0 until c if i - t - s > 0 do
          mu1 = mu1 + (
            for j <- i - t to i if M(vs(i - t - s - 1), vs(j)) yield 1
          ).sum
          val next = S(i - t - 1)(s) + mu0 + mu1
          if next >= best then
            best = next
            link = s
        S(i)(t) = best
        B(i)(t) = link
      end for
    end for

    // println(S.map(_.mkString(", ")).mkString("\n"))
    val (res, k0) = S(g.numberOfVertices - 1).zipWithIndex.max
    val bins = mutable.ArrayBuffer(k0 + 1)
    var (i, j, k) = (g.numberOfVertices - 1, B(g.numberOfVertices - 1)(k0), k0)
    while j != -1 do
      i -= k + 1
      k = j
      j = B(i)(k)
      bins += k + 1
    (objVal = res, binSizes = bins.reverse.toIndexedSeq)
  end apply

  def bfsOrder(graph: SimpleGraph) =
    val start = graph.vertices.minBy(_.neighbors.size).id
    breadthFirstSearch(graph, start)

  def pcaOrder(graph: SimpleGraph) =
    val m =
      floydWarshallApsp(graph.numberOfVertices, withUnitWeights(graph, 1.0))
    val c0 = firstPrincipalComponent(m)
    ArraySeq.unsafeWrapArray(c0.toArray).zipWithIndex.sortBy(_._1).map(_._2)

  def firstPrincipalComponent(m: RealMatrix) =
    Matrix.meanCenterInPlace(m)
    val cov = Covariance(m).getCovarianceMatrix
    val ed = EigenDecomposition(cov)
    val firstIndex = ed.getRealEigenvalues.zipWithIndex.maxBy(_._1)._2
    val firstVector = ed.getV.getColumnVector(firstIndex)
    m.operate(firstVector)

  def mkBuckets(order: IndexedSeq[Int], binSizes: IndexedSeq[Int]) =
    val res = Array.fill(order.size)(-1)
    var i = 0
    for (size, cid) <- binSizes.zipWithIndex do
      i += size
      for v <- order.slice(i - size, i) do res(v) = cid
    res

  def orderFromBuckets(buckets: IndexedSeq[Int], seed: Long = 0x99c0ffee) =
    val rnd = util.Random(seed)
    buckets.zipWithIndex
      .map((c, i) => (i, (c, rnd.nextDouble())))
      .sortBy(_._2)
      .map(_._1)

  def refineClustering(
      graph: SimpleGraph,
      buckets: IndexedSeq[Int],
      capacity: Int,
      seed: Long
  ) =
    val order = orderFromBuckets(buckets, seed)
    val (objVal = objVal, binSizes = binSizes) = apply(graph, capacity, order)
    val res = mkBuckets(order, binSizes)
    (objVal = objVal, buckets = res)
  end refineClustering

  def refineClustering(cg: ClusterGraph, capacity: Int, seed: Long) =
    val order = orderFromBuckets(cg.mapping, seed)
    val (objVal = objVal, binSizes = binSizes) = apply(cg.asSimple, capacity, order)
    val res = mkBuckets(order, binSizes)
    (objVal = objVal, buckets = res)

end OrderedCC
