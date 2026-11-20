// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.io

import chunkychains.wrap
import chunkychains.core.{SimpleGraph, ClusterGraph}, SimpleGraph.*

import org.jgrapht.graph as J, org.jgrapht.nio as io

import scala.jdk.CollectionConverters.*
import collection.mutable

object GraphIO:
  def safeReadGv(path: os.Path) =
    val dot = scala.util.Try:
      readGv(path).simpleGraph
    if dot.isFailure then println(s"[FAILURE] ${path.baseName}: ${dot.failed.get.getMessage()}")
    dot

  def readGv(src: os.Path) =
    val graphBuffer = J.SimpleGraph[Integer, J.DefaultEdge](classOf[J.DefaultEdge])
    val importer = io.dot.DOTImporter[Integer, J.DefaultEdge]()
    importer.setVertexFactory: s =>
      s.toIntOption.getOrElse(sys.error(s"symbolic ids are unsupported: $s"))
    val vAttrs = mutable.HashMap.empty[Int, Attrs]
    importer.addVertexAttributeConsumer: (pair, attr) =>
      vAttrs
        .getOrElseUpdate(pair.getFirst(), Attrs())
        .set(pair.getSecond(), attr.getValue())
    val eAttrs = mutable.HashMap.empty[J.DefaultEdge, Attrs]
    importer.addEdgeAttributeConsumer: (pair, attr) =>
      if pair.getFirst != null then
        eAttrs
          .getOrElseUpdate(pair.getFirst(), Attrs())
          .set(pair.getSecond(), attr.getValue())
    val gAttrs = Attrs()
    importer.addGraphAttributeConsumer: (key, attr) =>
      gAttrs += key -> attr.getValue()
    importer.importGraph(graphBuffer, src.toIO)
    val graph = SimpleGraph:
      def mkLinks(id: Int) = graphBuffer
        .edgesOf(id)
        .asScala
        .map: e =>
          val to = graphBuffer.getEdgeTarget(e).toInt
          if to == id then graphBuffer.getEdgeSource(e).toInt else to
        .toSeq
      val n = graphBuffer.vertexSet().size()
      val vertices = mutable.ArrayBuffer.fill(n)(Vertex(-1, Seq.empty))
      for id <- graphBuffer.vertexSet().asScala do vertices(id) = Vertex(id, mkLinks(id))
      vertices.toIndexedSeq
    val vAttrsSeq =
      val zero = Attrs()
      val res = Array.fill(graph.numberOfVertices)(zero)
      for (i, attr) <- vAttrs do res(i) = attr
      res.wrap
    val eAttrsResolved = eAttrs
      .map: (e, a) =>
        Edge(graphBuffer.getEdgeSource(e), graphBuffer.getEdgeTarget(e)).undirected -> a
      .toMap
      .withDefault(_ => Attrs())

    ProtoGraph(graph, vAttrsSeq, eAttrsResolved, gAttrs)
  end readGv

  class ProtoGraph private[GraphIO] (
      g: SimpleGraph,
      va: IndexedSeq[Attrs],
      ea: Map[Edge, Attrs],
      ga: Attrs
  ):
    def simpleGraph = g
    def vertexAttributes = va
    def edgeAttributes = ea
    def graphAttributes = ga
    def vertexLabels = vertexAttributes.map(_.label)
    def clusterGraph =
      val mapping = vertexAttributes.map(_.bucket)
      require(mapping.forall(_ >= 0))
      ClusterGraph(g, mapping)
  end ProtoGraph

  def writeGv(
      g: ClusterGraph,
      vtxAttrs: IndexedSeq[Attrs],
      edgeAttrs: Map[Edge, Attrs],
      graphAttrs: Attrs
  ) =
    val buf = J.SimpleGraph[Integer, J.DefaultEdge](classOf[J.DefaultEdge])
    (0 until g.numberOfVertices).foreach: v =>
      buf.addVertex(v)
      vtxAttrs(v) += "bucket" -> g.cluster(v).toString
    g.edges.foreach(e => buf.addEdge(e.from, e.to))
    val ex = io.dot.DOTExporter[Integer, J.DefaultEdge](_.toString)
    ex.setVertexAttributeProvider: vertexId =>
      val map: java.util.Map[String, io.Attribute] = java.util.HashMap()
      for (key, value) <- vtxAttrs(vertexId) do
        map.put(key, io.DefaultAttribute.createAttribute(value))
      map
    ex.setEdgeAttributeProvider: edge =>
      val map: java.util.Map[String, io.Attribute] = java.util.HashMap()
      for (key, value) <- edgeAttrs(Edge(buf.getEdgeSource(edge), buf.getEdgeTarget(edge))) do
        map.put(key, io.DefaultAttribute.createAttribute(value))
      map
    ex.setGraphAttributeProvider: () =>
      val map: java.util.Map[String, io.Attribute] = java.util.HashMap()
      for (key, value) <- graphAttrs do map.put(key, io.DefaultAttribute.createAttribute(value))
      map
    val out = java.io.StringWriter()
    ex.exportGraph(buf, out)
    out.toString()
  end writeGv

  def writePlainGv(g: SimpleGraph) =
    val buf = J.SimpleGraph[Integer, J.DefaultEdge](classOf[J.DefaultEdge])
    for v <- 0 until g.numberOfVertices do buf.addVertex(v)
    for e <- g.edges do buf.addEdge(e.from, e.to)
    val ex = io.dot.DOTExporter[Integer, J.DefaultEdge](_.toString)
    val out = java.io.StringWriter()
    ex.exportGraph(buf, out)
    out.toString()
end GraphIO
