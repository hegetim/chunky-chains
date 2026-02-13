package chunkychains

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

  def cluster(vtx: Int) = vtx2cluster(vtx)
  def verticesInCluster(cluster: Int) = clusters(cluster)
  def asClusterEdge(edge: Edge) = Edge(cluster(edge.from), cluster(edge.to))
end ClusterGraph
