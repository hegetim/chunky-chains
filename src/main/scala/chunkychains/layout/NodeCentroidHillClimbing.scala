// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import core.{SimpleGraph, Subgraph}, SimpleGraph.*
import collection.mutable

class NodeCentroidHillClimbing(g: SimpleGraph):
  private val lambda = 0.95

  private val f = (0 until g.numberOfVertices).toArray
  private val left = Array.fill(g.numberOfVertices)(-1)
  private val right = Array.fill(g.numberOfVertices)(-1)
  private var bandwidth = Int.MaxValue
  private var bestBw = Int.MaxValue

  refresh()

  def initialize(start: Int) =
    val bfsOrder = breadthFirstSearch(g, start)
    for (v, i) <- bfsOrder.zipWithIndex do f(v) = i
    refresh()

  def nodeCentroids() =
    if bandwidth < bestBw then stash()
    val w = f.map(_.toDouble)
    val c = Array.fill(g.numberOfVertices)(1)
    for Edge(u, v) <- g.edges if len(u, v) >= lambda * bandwidth do
      w(u) += f(v)
      c(u) += 1
      w(v) += f(u)
      c(v) += 1
    for i <- 0 until g.numberOfVertices do w(i) = w(i) / c(i)
    for (v, i) <- (0 until g.numberOfVertices).sortBy(w(_)).zipWithIndex do f(v) = i
    refresh()
  end nodeCentroids

  private def refresh() =
    for v <- 0 until g.numberOfVertices do updateLR(v)
    updateBandwidth()

  private def swap(u: Int, v: Int) =
    val tmp = f(u)
    f(u) = f(v)
    f(v) = tmp
    val dirty = mutable.BitSet(u, v)
    dirty ++= g(u).neighbors
    dirty ++= g(v).neighbors
    for x <- dirty do updateLR(x)
    updateBandwidth()

  private def updateLR(v: Int) =
    var (l, vl, r, vr) = (Int.MaxValue, -1, Int.MinValue, -1)
    for u <- g(v).neighbors do
      if f(u) < l then { l = f(u); vl = u }
      if f(u) > r then { r = f(u); vr = u }
    left(v) = vl
    right(v) = vr

  private def updateBandwidth() =
    var acc = -1
    for v <- 0 until left.length do acc = acc max len(left(v), v)
    bandwidth = acc

  private inline def len(u: Int, v: Int) = (f(u) - f(v)).abs

  private def isCrit(bw: Int, v: Int) =
    val bwv = len(left(v), v) max len(v, right(v))
    if bwv < bw then 0 else if bwv == bw then 1 else 2

  private def isCritSwapped(bw: Int, v: Int, u: Int) =
    val bwv = len(left(v), u) max len(u, right(v)) max len(u, v)
    if bwv < bw then 0 else if bwv == bw then 1 else 2

  private def critNeighbors(v: Int) =
    val min = f(left(v))
    val max = f(right(v))
    val mid = (min + max) / 2
    val delta = (mid - f(v)).abs
    g(v).neighbors.iterator.filter(u => (mid - f(u)).abs < delta)

  def hillClimbing() =
    var canImprove = true
    while canImprove do
      canImprove = false
      for v <- 0 until g.numberOfVertices if isCrit(bandwidth, v) == 1 do
        var foundIt = false
        for u <- critNeighbors(v) if !foundIt do
          val (cv, ccv) = (isCrit(bandwidth, v), isCritSwapped(bandwidth, v, u))
          val (cu, ccu) = (isCrit(bandwidth, u), isCritSwapped(bandwidth, u, v))
          if ccu <= cu && ccv <= cv && (ccu + ccv) < (cu + cv) then
            val old = bandwidth
            swap(u, v)
            canImprove = true
            assert(bandwidth <= old, s"hc step increased bw from $old to $bandwidth")
            foundIt = true
          end if
        end for
      end for
    end while
  end hillClimbing

  def run() =
    val times = (200 / Math.pow(2, Math.log10(g.numberOfEdges) - 1)).toInt
    for v <- 0 until g.numberOfVertices do
      stash()
      initialize(v)
      for j <- 0 to times do
        nodeCentroids()
        if j % 2 == 0 then hillClimbing()
      restoreIfBetter()
    val (_, order) = f.zipWithIndex.sortBy(_._1).unzip
    (bw = bandwidth, order = order.wrap)
  end run

  def coloring = f.toIndexedSeq

  private val stack = mutable.ArrayDeque.empty[(Int, Array[Int])]
  def stash() =
    stack += bandwidth -> f.clone()
    bestBw = bestBw min bandwidth
  def restoreIfBetter() =
    var bestBw = bandwidth
    var dirty = false
    while stack.nonEmpty do
      val (bw, ff) = stack.removeLast()
      if bw < bestBw then
        Array.copy(ff, 0, f, 0, f.length)
        bestBw = bw
        dirty = true
    if dirty then refresh()
    bestBw
  end restoreIfBetter
end NodeCentroidHillClimbing

object NodeCentroidHillClimbing:
  /** Run NCHC on each nontrivial component and append isolated vertices. */
  def runDisconnected(g: SimpleGraph) =
    if g.numberOfVertices == 0 then (bw = 0, order = IndexedSeq.empty[Int])
    else
      val order = mutable.ArrayBuffer.empty[Int]
      val isolated = mutable.ArrayBuffer.empty[Int]
      var bandwidth = 0
      for component <- Subgraph.splitIntoComponents(g) do
        val part = component.asGraph
        if part.numberOfVertices == 1 then isolated += component.formerly(0)
        else
          val result = NodeCentroidHillClimbing(part).run()
          bandwidth = bandwidth max result.bw
          order ++= result.order.map(component.formerly)
      (bw = bandwidth, order = (order ++ isolated).toIndexedSeq)
  end runDisconnected
end NodeCentroidHillClimbing

@main def testNchc =
  val g = draw.BiLinearSamples.aconetBase
  println(NodeCentroidHillClimbing(g).run().bw)
