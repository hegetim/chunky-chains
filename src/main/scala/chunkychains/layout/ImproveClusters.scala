// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import chunkychains.core.{ClusterGraph, SimpleGraph}, SimpleGraph.AdjacencyMatrix
import collection.mutable

import ImproveClusters.*

class ImproveClusters(g: ClusterGraph):
  private val buckets = Array.from(g.mapping)
  private val adj = AdjacencyMatrix(g.asSimple)

  require(!g.hasLongEdges)
  println(s"[DEBUG] before: ${g.edgeRating}")

  def run() =
    for cid <- (0 until g.numberOfClusters - 1) do while improveCluster(cid) do ()
    val res = ClusterGraph(g.asSimple, buckets.wrap)
    assert(!res.hasLongEdges, "improve produced long edges")
    println(s"[DEBUG] after: ${res.edgeRating}")
    res

  private def verticesInCluster(cid: Int) =
    val res = mutable.ArrayBuffer.empty[Int]
    for (bucket, vtx) <- buckets.iterator.zipWithIndex do if bucket == cid then res += vtx
    res

  private def swap(u: Int, v: Int) =
    val tmp = buckets(u)
    buckets(u) = buckets(v)
    buckets(v) = tmp

  private def improveCluster(cid: Int) =
    val here = mutable.ArrayBuffer.empty[Rec]
    val next = mutable.ArrayBuffer.empty[Rec]

    for
      u <- verticesInCluster(cid)
      if g(u).neighbors.forall(buckets(_) >= cid)
    do
      val intra = g(u).neighbors.count(buckets(_) == cid)
      val inter = g(u).neighbors.count(buckets(_) == cid + 1)
      here += Rec(u, intra, inter)

    for
      u <- verticesInCluster(cid + 1)
      if g(u).neighbors.forall(buckets(_) <= cid + 1)
    do
      val intra = g(u).neighbors.count(buckets(_) == cid + 1)
      val inter = g(u).neighbors.count(buckets(_) == cid)
      next += Rec(u, intra, inter)

    val best =
      if here.nonEmpty && next.nonEmpty then
        (for u <- here; v <- next yield
          val score = u.score + v.score - (if adj(u.id, v.id) then 2 else 0)
          (u = u, v = v, score = score)
        ).filter(_.score > 0).maxByOption(_.score)
      else None

    best match
      case Some((u = u, v = v, score = score)) =>
        println(s"[DEBUG] cluster #$cid: swapping ${u.id} <-> ${v.id} (score: $score)")
        swap(u.id, v.id)
        true
      case None => false
  end improveCluster
end ImproveClusters

object ImproveClusters:
  private[ImproveClusters] case class Rec(id: Int, intra: Int, inter: Int):
    def score = inter - intra
    override def toString() = s"$id [$intra|$inter]"
