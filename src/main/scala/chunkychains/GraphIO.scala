package chunkychains

import core.{SimpleGraph, ClusterGraph}, SimpleGraph.*

import org.jgrapht.nio.gml, org.jgrapht.util.SupplierUtil,
  org.jgrapht.graph as J, org.jgrapht.nio as IO

import scala.jdk.CollectionConverters.*
import collection.mutable

object GraphIO:
  def safeReadGml(path: os.Path) =
    val gml = scala.util.Try:
      readGml(path).simpleGraph
    if gml.isFailure then
      println(s"[FAILURE] ${path.baseName}.gml: ${gml.failed.get.getMessage()}")
    gml

  def readGml(src: os.Path) =
    val graphBuffer = J.SimpleGraph[Integer, J.DefaultEdge](
      SupplierUtil.createIntegerSupplier(),
      SupplierUtil.createDefaultEdgeSupplier(),
      false
    )
    val importer = gml.GmlImporter[Integer, J.DefaultEdge]()
    importer.setVertexFactory(identity)
    val vAttrs = mutable.HashMap.empty[Int, Attrs]
    val eAttrs = mutable.HashMap.empty[J.DefaultEdge, Attrs]
    importer.addVertexAttributeConsumer: (pair, attr) =>
      vAttrs
        .getOrElseUpdate(pair.getFirst(), Attrs())
        .set(pair.getSecond(), attr.getValue())
    importer.addEdgeAttributeConsumer: (pair, attr) =>
      eAttrs
        .getOrElseUpdate(pair.getFirst(), Attrs())
        .set(pair.getSecond(), attr.getValue())
    importer.importGraph(graphBuffer, src.toIO)
    val jg = graphBuffer
    val graph = SimpleGraph:
      def mkLinks(id: Int) = jg
        .edgesOf(id)
        .asScala
        .map: e =>
          val to = jg.getEdgeTarget(e).toInt
          if to == id then jg.getEdgeSource(e).toInt else to
        .toSeq
      val n = jg.vertexSet().size()
      val vertices = mutable.ArrayBuffer.fill(n)(Vertex(-1, Seq.empty))
      for id <- jg.vertexSet().asScala do vertices(id) = Vertex(id, mkLinks(id))
      vertices.toIndexedSeq
    val vAttrsSeq =
      val zero = Attrs()
      val res = Array.fill(graph.numberOfVertices)(zero)
      for (i, attr) <- vAttrs do res(i) = attr
      res.wrap
    val eAttrsResolved = eAttrs
      .map: (e, a) =>
        Edge(jg.getEdgeSource(e), jg.getEdgeTarget(e)).undirected -> a
      .toMap

    ProtoGraph(graph, vAttrsSeq, eAttrsResolved)
  end readGml

  class ProtoGraph private[GraphIO] (
      g: SimpleGraph,
      va: IndexedSeq[Attrs],
      ea: Map[Edge, Attrs]
  ):
    def simpleGraph = g
    def vertexAttributes = va
    def edgeAttributes = ea
    def vertexLabels = vertexAttributes.map(_.label)
    def clusterGraph =
      val mapping = vertexAttributes.map(_.bucket)
      require(mapping.forall(_ >= 0))
      ClusterGraph(g, mapping)
  end ProtoGraph

  def writeGml(
      g: ClusterGraph,
      vtxAttrs: Map[Int, Attrs],
      edgeAttrs: Map[Edge, Attrs]
  ) =
    import gml.GmlExporter.Parameter.*
    val buf = J.SimpleDirectedGraph[Integer, J.DefaultEdge](
      SupplierUtil.createIntegerSupplier(),
      SupplierUtil.createDefaultEdgeSupplier(),
      false
    )
    (0 until g.numberOfVertices).foreach: v =>
      buf.addVertex(v)
      vtxAttrs(v) += "bucket" -> g.cluster(v).toString
    g.edges.foreach(e => buf.addEdge(e.from, e.to))
    val ex = gml.GmlExporter[Integer, J.DefaultEdge](IO.IntegerIdProvider(0))
    ex.setParameter(EXPORT_VERTEX_LABELS, true)
    ex.setParameter(EXPORT_CUSTOM_VERTEX_ATTRIBUTES, true)
    ex.setParameter(EXPORT_CUSTOM_EDGE_ATTRIBUTES, true)
    ex.setVertexAttributeProvider: vertexId =>
      val map: java.util.Map[String, IO.Attribute] = java.util.HashMap()
      vtxAttrs(vertexId).foreach: (key, value) =>
        map.put(key, IO.DefaultAttribute.createAttribute(value))
      map
    ex.setEdgeAttributeProvider: edge =>
      val map: java.util.Map[String, IO.Attribute] = java.util.HashMap()
      edgeAttrs(Edge(buf.getEdgeSource(edge), buf.getEdgeTarget(edge))).foreach:
        (key, value) => map.put(key, IO.DefaultAttribute.createAttribute(value))
      map
    val out = java.io.StringWriter()
    ex.exportGraph(buf, out)
    out.toString()
  end writeGml
end GraphIO
