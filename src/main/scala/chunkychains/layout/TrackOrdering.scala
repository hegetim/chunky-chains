// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.layout

import chunkychains.LR
import chunkychains.draw.{ChainEmbedding, CrossingCount}
import chunkychains.draw.ChainEmbedding.Track
import scala.collection.mutable

/** Order each transition independently, keeping all vertex positions and side splits fixed. */
object TrackOrdering:
  def run(embedding: ChainEmbedding, tracks: IndexedSeq[Seq[Track]]): (Long, ChainEmbedding) =
    require(embedding.numberOfClusters >= 2 && !embedding.base.hasLongEdges)
    require(tracks.size == embedding.numberOfClusters - 1, "expected one gate per transition")
    val ordered = tracks.zipWithIndex.map: (gate, cid) =>
      val items = gate.toIndexedSeq
      val costs = pairCosts(embedding, cid, items)
      val weights = preferences(costs)
      greedyOrder(weights).map(items)
    val result = embedding.copy(tracks = ordered)
    // Pair costs omit crossings independent of the gate permutations.
    (CrossingCount(result), result)
  end run

  /** Cost of placing i before j in drawing order. Ranks increase in the preferred track direction:
    * opposite to the upper boundary traversal, along the lower one.
    */
  private[chunkychains] def pairCosts(emb: ChainEmbedding, cid: Int, gate: IndexedSeq[Track]) =
    val upper = (emb.group(cid, LR.Right) ++ emb.group(cid, LR.Left)).reverse.zipWithIndex.toMap
    val lower = (emb.group(cid + 1, LR.Left) ++ emb.group(cid + 1, LR.Right)).zipWithIndex.toMap
    val endpoints = gate.map: t =>
      require(
        t.fromCluster == cid && t.fromVertices.nonEmpty && t.toVertices.nonEmpty &&
          t.fromVertices.forall(upper.contains) && t.toVertices.forall(lower.contains),
        s"invalid track in transition $cid"
      )
      (t.fromVertices.iterator.map(upper).toArray, t.toVertices.iterator.map(lower).toArray)
    // Equal ranks are shared endpoints, not crossings.
    def inversions(a: Array[Int], b: Array[Int]): Long =
      a.iterator.map(x => b.count(_ < x).toLong).sum
    Array.tabulate(gate.size, gate.size): (i, j) =>
      if i == j then 0L
      else
        val (a, b) = endpoints(i)
        val (c, d) = endpoints(j)
        inversions(a, c) + inversions(b, d)
  end pairCosts

  /** Weight of i -> j is the extra cost of violating the preference for i before j. */
  private[chunkychains] def preferences(costs: Array[Array[Long]]) =
    Array.tabulate(costs.length, costs.length)((i, j) => (costs(j)(i) - costs(i)(j)) max 0L)

  /** Weighted feedback arc set heuristic. Peel sources to the left and sinks to the right. In a
    * cycle, put the largest outgoing-minus-incoming weight on the left. With a dense weight matrix
    * this takes quadratic time, including degree updates.
    */
  private[chunkychains] def greedyOrder(weights: Array[Array[Long]]): IndexedSeq[Int] =
    val remaining = mutable.BitSet.fromSpecific(weights.indices)
    val out = weights.map(_.sum)
    val in = Array.tabulate(weights.length)(j => weights.iterator.map(_(j)).sum)
    val order = mutable.ArrayDeque.empty[Int]
    val suffix = mutable.ArrayDeque.empty[Int]
    while remaining.nonEmpty do
      val v = remaining
        .find(in(_) == 0)
        .orElse(remaining.find(out(_) == 0))
        .getOrElse(remaining.maxBy(i => out(i) - in(i)))
      if out(v) == 0 && in(v) != 0 then suffix.prepend(v) else order.append(v)
      remaining -= v
      for u <- remaining do
        out(u) -= weights(u)(v)
        in(u) -= weights(v)(u)
    end while
    (order ++ suffix).toIndexedSeq
  end greedyOrder
end TrackOrdering
