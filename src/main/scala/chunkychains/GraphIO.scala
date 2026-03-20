package chunkychains

import core.SimpleGraph, SimpleGraph.*

import org.jgrapht.nio.gml, org.jgrapht.util.SupplierUtil,
  org.jgrapht.graph as J

import scala.jdk.CollectionConverters.*
import collection.mutable

object GraphIO:
  def safeReadGml(path: os.Path) =
    val gml = scala.util.Try:
      readGml(path.toIO).graph
    if gml.isFailure then
      println(s"[FAILURE] ${path.baseName}.gml: ${gml.failed.get.getMessage()}")
    gml

  def readGml(src: java.io.File) =
    val graphBuffer = J.SimpleGraph[Integer, J.DefaultEdge](
      SupplierUtil.createIntegerSupplier(),
      SupplierUtil.createDefaultEdgeSupplier(),
      false
    )
    val importer = gml.GmlImporter[Integer, J.DefaultEdge]()
    importer.setVertexFactory(identity)
    val attrs = mutable.HashMap.empty[Integer, VertexAttrs]
    importer.addVertexAttributeConsumer: (vertexPlusLabel, attr) =>
      vertexPlusLabel.getSecond() match
        case "label" =>
          attrs += vertexPlusLabel.getFirst() -> VertexAttrs(attr.getValue())
        case _ => // println(s"unknown attribute $attr of vertex $vertexPlusLabel")
    importer.importGraph(graphBuffer, src)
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

    (graph = graph, attrs = attrs)
  end readGml
end GraphIO
