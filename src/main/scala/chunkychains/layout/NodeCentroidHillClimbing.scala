package chunkychains
package layout

import core.SimpleGraph, SimpleGraph.*
import collection.mutable, util.Random

class NodeCentroidHillClimbing(g: SimpleGraph):
  private val lambda = 0.95

  private val f = (0 until g.numberOfVertices).toArray
  private var bestBw = Int.MaxValue

  def initialize(start: Int) =
    val bfsOrder = breadthFirstSearch(g, start)
    for (v, i) <- bfsOrder.zipWithIndex do f(v) = i

  def bandwidth = g.edges.map(e => (f(e.from) - f(e.to)).abs).max

  def nodeCentroids() =
    val bw = bandwidth
    if bw < bestBw then stash()
    val w = f.map(_.toDouble)
    val c = Array.fill(g.numberOfVertices)(1)
    for Edge(u, v) <- g.edges if (f(u) - f(v)).abs >= lambda * bw do
      w(u) += f(v)
      c(u) += 1
      w(v) += f(u)
      c(v) += 1
    for i <- 0 until g.numberOfVertices do w(i) = w(i) / c(i)
    for (v, i) <- (0 until g.numberOfVertices).sortBy(w(_)).zipWithIndex do
      f(v) = i
  end nodeCentroids

  private def isCrit(bw: Int, v: Int) =
    val fv = f(v)
    val d = (for u <- g(v).neighbors yield (f(u) - fv).abs).max
    if d < bw then 0 else if d == bw then 1 else 2

  private def isCritSwapped(bw: Int, v: Int, u: Int) =
    val fv = f(u)
    val d = (for x <- g(v).neighbors
    yield ((if x == u then f(v) else f(x)) - fv).abs).max
    if d < bw then 0 else if d == bw then 1 else 2

  private def critNeighbors(v: Int) =
    val min = g(v).neighbors.map(f(_)).min
    val max = g(v).neighbors.map(f(_)).max
    val mid = (min + max) / 2
    g(v).neighbors.filter(u => (mid - f(u)).abs < (mid - f(v)).abs)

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
            val tmp = f(u)
            f(u) = f(v)
            f(v) = tmp
            canImprove = true
            val bwnew = bandwidth
            assert(
              bwnew <= bw, {
                println(s"current labelling ${f.mkString("[", ", ", "]")}")
                s"hc step increased bw from $bw to $bwnew"
              }
            )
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
    (bw = bandwidth, order = order)
  end run

  private val stack = mutable.ArrayBuffer.empty[(Int, Array[Int])]
  def stash() = stack += bandwidth -> f.clone()
  def restoreIfBetter() =
    var bestBw = bandwidth
    while stack.nonEmpty do
      val (bw, ff) = stack.remove(stack.size - 1)
      if bw < bestBw then
        Array.copy(ff, 0, f, 0, f.length)
        bestBw = bw
    bestBw
end NodeCentroidHillClimbing
