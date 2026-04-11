package chunkychains
package layout

import chunkychains.core.{ClusterGraph, SimpleGraph},
  SimpleGraph.AdjacencyMatrix
import collection.mutable

import ImproveClusters.*

class ImproveClusters(g: ClusterGraph):
  private val buckets = Array.from(g.mapping)
  private val adj = AdjacencyMatrix(g.asSimple)

  require(!g.hasLongEdges)
  println(s"[DEBUG] before: ${g.edgeRating}")

  def run() =
    (0 until g.numberOfClusters - 1).foreach(improveCluster)
    val res = ClusterGraph(g.asSimple, buckets.wrap)
    println(s"[DEBUG] after: ${res.edgeRating}")
    res

  private def swap(u: Int, v: Int) =
    val tmp = buckets(u)
    buckets(u) = buckets(v)
    buckets(v) = tmp

  private def improveCluster(cid: Int) =
    val here = mutable.ArrayBuffer.empty[Rec]
    val next = mutable.ArrayBuffer.empty[Rec]

    for
      u <- g.verticesInCluster(cid)
      if g(u).neighbors.forall(g.cluster(_) >= cid)
    do
      val intra = g(u).neighbors.count(g.cluster(_) == cid)
      val inter = g(u).neighbors.count(g.cluster(_) == cid + 1)
      here += Rec(u, intra, inter)

    for
      u <- g.verticesInCluster(cid + 1)
      if g(u).neighbors.forall(g.cluster(_) <= cid + 1)
    do
      val intra = g(u).neighbors.count(g.cluster(_) == cid + 1)
      val inter = g(u).neighbors.count(g.cluster(_) == cid)
      next += Rec(u, intra, inter)

    var canImprove = here.nonEmpty && next.nonEmpty
    while canImprove do
      (0 until here.length)
        .flatMap: i =>
          (0 until next.length).map: j =>
            val score =
              here(i).score + next(j).score
                - (if adj(here(i).id, next(j).id) then 2 else 0)
            (i = i, j = j, score = score)
        .filter(_.score > 0)
        .maxByOption(_.score) match
        case Some((i, j, s)) =>
          println(s"[DEBUG] cluster #$cid: swapping $i <-> $j (score: $s)")
          here(i).swap(adj(here(i).id, next(j).id))
          next(j).swap(adj(here(i).id, next(j).id))
          swap(here(i).id, next(j).id)
          val tmp = here(i)
          here(i) = next(j)
          next(j) = tmp
        case None => canImprove = false
      end match
    end while
  end improveCluster
end ImproveClusters

object ImproveClusters:
  private[ImproveClusters] class Rec(
      val id: Int,
      var intra: Int,
      var inter: Int
  ):
    def score = inter - intra
    def swap(otherIsAdjacent: Boolean) =
      val tmp = intra
      intra = inter - (if otherIsAdjacent then 1 else 0)
      inter = tmp + (if otherIsAdjacent then 1 else 0)
  end Rec
end ImproveClusters
