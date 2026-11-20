// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.core

import scala.collection.mutable

import SimpleGraph.*

class ClusterGraph(base: SimpleGraph, vtx2cluster: IndexedSeq[Int]):
  export base.*

  private lazy val clusters =
    val k = vtx2cluster.max + 1
    val tmp = mutable.ArrayBuffer.fill(k)(mutable.ArrayBuffer.empty[Int])
    vtx2cluster.zipWithIndex.foreach((cluster, vtx) => tmp(cluster) += vtx)
    tmp.map(_.toIndexedSeq).toIndexedSeq

  val numberOfClusters = vtx2cluster.max + 1

  def edgesInCluster(clusterId: Int) =
    require(0 <= clusterId && clusterId < numberOfClusters)
    for
      u <- clusters(clusterId)
      v <- vertices(u).neighbors
      if u < v && vtx2cluster(v) == clusterId
    yield Edge(u, v)

  def edgesToNextCluster(clusterId: Int) =
    require(0 <= clusterId && clusterId < numberOfClusters - 1)
    for
      u <- clusters(clusterId)
      v <- vertices(u).neighbors
      if vtx2cluster(v) == clusterId + 1
    yield Edge(u min v, u max v)

  def cluster(vtx: Int) = vtx2cluster(vtx)
  def verticesInCluster(cluster: Int) = clusters(cluster)
  def asClusterEdge(edge: Edge) = Edge(cluster(edge.from), cluster(edge.to))

  def hasLongEdges =
    edges.exists(e => (cluster(e.from) - cluster(e.to)).abs > 1)

  def isShortEdge(e: Edge) = (cluster(e.from) - cluster(e.to)).abs <= 1

  def edgeRating =
    val intra = edges.count(e => cluster(e.from) == cluster(e.to))
    val inter = edges.count(e => (cluster(e.from) - cluster(e.to)).abs == 1)
    val long = edges.count(e => (cluster(e.from) - cluster(e.to)).abs > 1)
    (intra = intra, inter = inter, long = long)

  def mapping = vtx2cluster
  def asSimple = base
end ClusterGraph

object ClusterGraph:
  def fromBuckets(g: SimpleGraph, buckets: IndexedSeq[Int]) =
    val min = buckets.min
    ClusterGraph(g, buckets.map(_ - min))

  def stripLongEdges(g: ClusterGraph) =
    if g.hasLongEdges then
      val buf = GraphBuffer.reserve(g.numberOfVertices)
      val edges = mutable.ArrayBuffer.empty[Edge]
      for e @ Edge(u, v) <- g.edges do
        if (g.cluster(u) - g.cluster(v)).abs < 2 then buf += e
        else edges += e
      val simple = buf.mkGraph
      simple.assertNoMultiEdges
      val res = ClusterGraph(simple, g.mapping)
      assert(!res.hasLongEdges && res.edgeRating.long == 0, "failed to strip long edges")
      (graph = res, longEdges = edges.toSeq)
    else (graph = g, longEdges = Seq.empty)
end ClusterGraph
