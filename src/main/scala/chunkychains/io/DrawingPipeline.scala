// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.io

import chunkychains.{Algos, wrap}
import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.draw.{Drawing, PearlChainStyles, SvgUtils}
import chunkychains.layout.{ConGreedy, NodeCentroidHillClimbing, OrderedCC}

/** Initial non-confluent drawing path; it does not refine a supplied arrangement. */
object DrawingPipeline:
  def defaultCapacity(g: SimpleGraph): Int =
    val limit = (g.numberOfVertices / 2) max 1
    val maxDegree = g.vertices.map(_.degree).maxOption.getOrElse(0)
    math.min(limit.toLong, math.max(1L, (3L * maxDegree + 1) / 2)).toInt

  def arrange(g: SimpleGraph, capacity: Int): ClusterGraph =
    Algos.arrangeHeur(g, capacity, "safe")

  def arrangeOrdered(g: SimpleGraph, capacity: Int, order: IndexedSeq[Int]): ClusterGraph =
    val (binSizes = sizes) = OrderedCC(g, capacity, order)
    ClusterGraph.fromBuckets(g, OrderedCC.mkBuckets(order, sizes).wrap)

  /** Best capacity found for this ordering; this is an upper bound, not a proof. */
  def heuristicWidth(g: SimpleGraph): (cg: ClusterGraph, c: Int) =
    g.assertNonEmpty
    val order = NodeCentroidHillClimbing.runDisconnected(g).order
    var lo = 1
    var hi = (g.numberOfVertices + 1) / 2
    var best = arrangeOrdered(g, hi, order)
    while lo <= hi do
      val c = lo + (hi - lo) / 2
      val cg = arrangeOrdered(g, c, order)
      if cg.hasLongEdges then lo = c + 1
      else
        best = cg
        hi = c - 1
    (cg = best, c = (0 until best.numberOfClusters).map(best.verticesInCluster(_).size).max)
  end heuristicWidth

  def html(in: GraphIO.ProtoGraph, arrangement: ClusterGraph, title: String): String =
    require(arrangement.numberOfClusters >= 2, "Single-bucket drawings are not supported yet")
    val (graph = shortGraph, longEdges = longEdges) = ClusterGraph.stripLongEdges(arrangement)
    val embedding = ConGreedy(shortGraph).mkEmbedding.copy(longEdges = longEdges)
    val labels =
      in.vertexLabels.zipWithIndex.map((label, id) => if label.nonEmpty then label else id.toString)
    val styles = PearlChainStyles.attrsLight(_, in.vertexAttributes, in.edgeAttributes)
    val svg = Drawing.withDefaults(_.copy(useSafeGeo = false), styles)(embedding, labels).mkSvg
    s"<!doctype html>\n${SvgUtils.wrapHtml(svg, title)}"
end DrawingPipeline
