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
end ClusterGraph
