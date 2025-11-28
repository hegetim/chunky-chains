import scala.collection.mutable

def safeReadGml(path: os.Path) =
  val gml = scala.util.Try:
    readGml(path.toIO).graph
  if gml.isFailure then
    println(s"[FAILURE] ${path.baseName}.gml: ${gml.failed.get.getMessage()}")
  gml

def readGml(src: java.io.File) =
  import scala.jdk.CollectionConverters.*
  import org.jgrapht.nio.gml, org.jgrapht.util.SupplierUtil
  import org.jgrapht.graph as J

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

def parsePath(s: String) = os.FilePath(s) match
  case path: os.RelPath => os.pwd / path
  case path: os.SubPath => os.pwd / path
  case path: os.Path    => path

case class VertexAttrs(label: String)

case class Vertex(id: Int, neighbors: Seq[Int]):
  def degree = neighbors.size
case class Edge(from: Int, to: Int):
  override def toString() = s"$from->$to"
case class WeightedEdge(from: Int, to: Int, weight: Double):
  def unweighted = Edge(from, to)

case class SimpleGraph(vertices: IndexedSeq[Vertex]):
  val numberOfVertices = vertices.size
  def apply(i: Int) = vertices(i)

  if vertices.exists(_.neighbors.isEmpty) then sys.error("isolated vertex")
  if vertices.exists(v => v.neighbors.size != v.neighbors.distinct.size) then
    sys.error("multi edges")
  if breadthFirstSearch(this, 0).size != numberOfVertices then
    sys.error("graph disconnected")

  lazy val numberOfEdges = vertices.map(_.neighbors.size).sum / 2
  lazy val edges = for
    u <- vertices
    v <- u.neighbors
    if v > u.id
  yield Edge(u.id, v)
end SimpleGraph

def breadthFirstSearch(g: SimpleGraph, start: Int) =
  val result = mutable.ArrayBuffer(start)
  val queue = mutable.ArrayDeque(start)
  val explored = mutable.BitSet(start)
  while queue.nonEmpty do
    val u = queue.removeHead()
    for v <- g(u).neighbors if !explored(v) do
      explored += v
      result += v
      queue += v
  result.toIndexedSeq
end breadthFirstSearch
