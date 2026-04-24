package chunkychains
package layout

import core.SimpleGraph, SimpleGraph.*
import collection.mutable

class NodeCentroidHillClimbing(g: SimpleGraph):
  private val lambda = 0.95

  private val f = (0 until g.numberOfVertices).toArray
  private var bestBw = Int.MaxValue
  private val left = Array.fill(g.numberOfVertices)(-1)
  private val right = Array.fill(g.numberOfVertices)(-1)
  refreshLR()

  def initialize(start: Int) =
    val bfsOrder = breadthFirstSearch(g, start)
    for (v, i) <- bfsOrder.zipWithIndex do f(v) = i
    refreshLR()

  def bandwidth =
    (0 until g.numberOfVertices).iterator.map(v => len(left(v), v) max len(v, right(v))).max

  def coloring = f.toIndexedSeq

  def nodeCentroids() =
    val bw = bandwidth
    if bw < bestBw then stash()
    val w = f.map(_.toDouble)
    val c = Array.fill(g.numberOfVertices)(1)
    for Edge(u, v) <- g.edges if len(u, v) >= lambda * bw do
      w(u) += f(v)
      c(u) += 1
      w(v) += f(u)
      c(v) += 1
    for i <- 0 until g.numberOfVertices do w(i) = w(i) / c(i)
    for (v, i) <- (0 until g.numberOfVertices).sortBy(w(_)).zipWithIndex do f(v) = i
    refreshLR()
  end nodeCentroids

  private def refreshLR() = for v <- 0 until g.numberOfVertices do updateLR(v)

  private def swap(u: Int, v: Int) =
    val tmp = f(u)
    f(u) = f(v)
    f(v) = tmp
    val dirty = mutable.BitSet(u, v)
    dirty ++= g(u).neighbors
    dirty ++= g(v).neighbors
    for x <- dirty do updateLR(x)

  private def updateLR(v: Int) =
    var (l, vl, r, vr) = (Int.MaxValue, -1, Int.MinValue, -1)
    for u <- g(v).neighbors do
      if f(u) < l then { l = f(u); vl = u }
      if f(u) > r then { r = f(u); vr = u }
    left(v) = vl
    right(v) = vr

  private inline def len(u: Int, v: Int) = (f(u) - f(v)).abs

  private def isCrit(bw: Int, v: Int) =
    val bwv = len(left(v), v) max len(v, right(v))
    if bwv < bw then 0 else if bwv == bw then 1 else 2

  private def isCritSwapped(bw: Int, v: Int, u: Int) =
    val bwv = len(left(v), u) max len(u, right(v)) max len(u, v)
    if bwv < bw then 0 else if bwv == bw then 1 else 2

  private def critNeighbors(v: Int) =
    val min = f(left(v)) // g(v).neighbors.iterator.map(f(_)).min
    val max = f(right(v)) // g(v).neighbors.iterator.map(f(_)).max
    val mid = (min + max) / 2
    val delta = (mid - f(v)).abs
    g(v).neighbors.iterator.filter(u => (mid - f(u)).abs < delta)

  def hillClimbing() =
    var canImprove = true
    var bw = bandwidth
    while canImprove do
      canImprove = false
      for v <- 0 until g.numberOfVertices if isCrit(bw, v) == 1 do
        var foundIt = false
        for u <- critNeighbors(v) if !foundIt do
          val (cv, ccv) = (isCrit(bw, v), isCritSwapped(bw, v, u))
          val (cu, ccu) = (isCrit(bw, u), isCritSwapped(bw, u, v))
          if ccu <= cu && ccv <= cv && (ccu + ccv) < (cu + cv) then
            swap(u, v)
            canImprove = true
            val bwnew = bandwidth
            if bwnew > bw then
              println(s"[DEBG] u=$u v=$v [cu=$cu ccu=$ccu cv=$cv ccv=$ccv] fu=${f(u)} fv=${f(v)}")
              println(s"[DEBG] lv=${left(v)} flv=${f(left(v))} rv=${right(v)} frv=${f(right(v))}")
              println(s"[DEBG] lu=${left(u)} flu=${f(left(u))} ru=${right(u)} fru=${f(right(u))}")
            assert(bwnew <= bw, s"hc step increased bw from $bw to $bwnew")
            bw = bwnew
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
    if dirty then refreshLR()
    bestBw
  end restoreIfBetter
end NodeCentroidHillClimbing

@main def testNchc =
  val g = draw.BiLinearSamples.aconetBase
  println(NodeCentroidHillClimbing(g).run().bw)
