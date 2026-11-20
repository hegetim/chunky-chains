// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.io

import chunkychains.{Algos, wrap}
import chunkychains.core.{ClusterGraph, SimpleGraph}
import chunkychains.core.SimpleGraph.Edge
import chunkychains.draw.{ChainEmbedding, Drawing, PearlChainStyles, SvgUtils}
import chunkychains.layout.{ConGreedy, ImproveClusters, NodeCentroidHillClimbing, OrderedCC}

/** Initial non-confluent drawing path; it does not refine a supplied arrangement. */
object DrawingPipeline:
  enum Labels:
    case Input, IdFallback, None

  case class DrawingOptions(
      safeGeometry: Boolean = false,
      inputStyles: Boolean = true,
      labels: Labels = Labels.Input
  )

  def vertexLabels(in: GraphIO.ProtoGraph, mode: Labels): IndexedSeq[String] =
    mode match
      case Labels.Input      => in.vertexLabels
      case Labels.IdFallback =>
        in.vertexLabels.zipWithIndex.map((label, id) =>
          if label.nonEmpty then label else id.toString
        )
      case Labels.None => in.vertexLabels.map(_ => "")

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

  /** Refine short edges, retaining the dense bucket limit when requested. */
  def optimizeHeuristic(
      shortGraph: ClusterGraph,
      capacity: Int,
      dense: Boolean = false
  ): ClusterGraph =
    require(!shortGraph.hasLongEdges, "heuristic optimization requires short edges")
    require(capacity > 0, "capacity must be positive")
    val n = shortGraph.numberOfVertices
    val effectiveCapacity = capacity min n
    val denseBound = (n + effectiveCapacity - 1) / effectiveCapacity
    require(!dense || shortGraph.numberOfClusters <= denseBound, "input exceeds dense bucket limit")
    val (buckets = buckets) =
      OrderedCC.refineClustering(shortGraph, effectiveCapacity, 0x99c0ffeeL)
    val refined = ClusterGraph.fromBuckets(shortGraph.asSimple, buckets.wrap)
    val start = if dense && refined.numberOfClusters > denseBound then shortGraph else refined
    ImproveClusters(start).run()
  end optimizeHeuristic

  /** The max-inner model only has variables for its bounded set of bucket indices. */
  def fitsMaxInnerModel(shortGraph: ClusterGraph, capacity: Int, dense: Boolean): Boolean =
    require(capacity > 0, "capacity must be positive")
    val n = shortGraph.numberOfVertices
    val bound = if dense then (n + capacity - 1) / capacity else (3 * n) / (2 * capacity)
    !shortGraph.hasLongEdges && shortGraph.mapping.forall(i => i >= 0 && i < bound) &&
    (0 until shortGraph.numberOfClusters).forall(i =>
      shortGraph.verticesInCluster(i).size <= capacity
    )

  /** Empty bucket slots can be removed without changing intra-bucket edges. */
  def compact(shortGraph: ClusterGraph): ClusterGraph =
    val ids = shortGraph.mapping.distinct.sorted.zipWithIndex.toMap
    ClusterGraph(shortGraph.asSimple, shortGraph.mapping.map(ids))

  def html(in: GraphIO.ProtoGraph, arrangement: ClusterGraph, title: String): String =
    val (graph = shortGraph, longEdges = longEdges) = ClusterGraph.stripLongEdges(arrangement)
    htmlFromParts(in, shortGraph, longEdges, title)

  /** Long edges remain annotations even if their endpoints move during optimization. */
  def htmlFromParts(
      in: GraphIO.ProtoGraph,
      shortGraph: ClusterGraph,
      longEdges: Seq[Edge],
      title: String
  ): String =
    require(shortGraph.numberOfClusters >= 2, "Single-bucket drawings are not supported yet")
    val embedding = ConGreedy(shortGraph).mkEmbedding
    render(in, embedding, longEdges, title, confluent = false)
  end htmlFromParts

  def render(
      in: GraphIO.ProtoGraph,
      embedding: ChainEmbedding,
      longEdges: Seq[Edge],
      title: String,
      confluent: Boolean,
      options: DrawingOptions = DrawingOptions()
  ): String =
    val labels = vertexLabels(in, options.labels)
    val styles: chunkychains.draw.Drawing.Config => chunkychains.draw.Styled.Styles =
      if options.inputStyles then
        PearlChainStyles.attrsLight(_, in.vertexAttributes, in.edgeAttributes)
      else PearlChainStyles.defaultLight
    val svg = Drawing
      .withDefaults(
        _.copy(useSafeGeo = options.safeGeometry, useConfluentEdges = confluent),
        styles
      )(embedding.copy(longEdges = longEdges), labels)
      .mkSvg
    s"<!doctype html>\n${SvgUtils.wrapHtml(svg, title)}"
  end render
end DrawingPipeline
