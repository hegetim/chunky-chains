//> using scala 3.7.3
//> using dep com.lihaoyi::os-lib:0.11.6
//> using dep org.jgrapht:jgrapht-io:1.5.2

import scala.collection.{BitSet, mutable}

val (graph, attrs) = readGml(parsePath(args(0)).toIO)
val binSize = 4

// println(mkChunkyChainIlp(graph, binSize))
// println(mkChunkyChainIlpIndex(graph, binSize))
// println(mkChunkyChainIlpMax(graph, binSize))
// println(
//   mkChunkyChainIlpMax2(
//     graph,
//     binSize,
//     useSymmetryConstraints = true,
//     useSecondaryObjective = true
//   )
// )
println(mkChunkyChainIlpVC(graph, binSize, useSecondaryObjective = true))

// val gicVc = greedyIndependentCover(graph)
// println(s"GIC: ${gicVc.size} $gicVc")
// println()
// val mdgVc = maximumDegreeGreedy(graph)
// println(s"MDG: ${mdgVc.size} $mdgVc")

def x(i: Int, v: Vertex) = s"x${i}_${v.id}"
def y(e: Edge) = s"y${e.from}_${e.to}"
def z(e: Edge) = s"z${e.from}_${e.to}"
def yj(j: Int, e: Edge) = s"y${j}_${e.from}_${e.to}"

def lpHeader(g: SimpleGraph, c: Int): String =
  s"\\ n=${g.numberOfVertices}, m=${g.numberOfEdges}, c=$c"

def lpHeader(g: SimpleGraph, c: Int, vc: BitSet): String =
  s"${lpHeader(g, c)}, vc=${vc.size}"

def binBound(g: SimpleGraph, c: Int) = (3 * g.numberOfVertices) / (2 * c)

def binExclusivity(g: SimpleGraph, c: Int, lambda: Int) = g.vertices.map: v =>
  (0 until lambda).map(x(_, v)).mkString(" ", " + ", " = 1")

def binCapacity(g: SimpleGraph, c: Int, lambda: Int) = (0 until lambda).map:
  i => g.vertices.map(x(i, _)).mkString(" ", " + ", s" <= $c")

def breakSymmetries(g: SimpleGraph, c: Int) =
  val tau = (g.numberOfVertices + c - 1) / c
  for i <- 0 until tau
  yield g.vertices.map(x(i, _)).mkString(" ", " + ", s" >= 1")

// ********************
// *     classic      *
// ********************

def mkChunkyChainIlp(g: SimpleGraph, c: Int) =
  val lambda = binBound(g, c)
  val b1 = binExclusivity(g, c, lambda)
  val b2 = binCapacity(g, c, lambda)
  val le = for
    e @ Edge(from, to) <- g.edges
    i <- 0 until lambda
    j <- i + 2 until lambda
    le <- Seq(
      s" ${x(i, g(from))} + ${x(j, g(to))} - ${y(e)} <= 1",
      s" ${x(i, g(to))} + ${x(j, g(from))} - ${y(e)} <= 1"
    )
  yield le
  val sym = breakSymmetries(g, c)
  val xs = (0 until lambda).flatMap(i => g.vertices.map(x(i, _)))
  s"""${lpHeader(g, c)}
    |Minimize
    | ${g.edges.map(y).mkString(" + ")}
    |Subject To
    |${(b1 ++ b2 ++ le ++ sym).mkString("\n")}
    |Binary\n ${xs.mkString(" ")}
    |End""".stripMargin

// ********************
// *      index       *
// ********************

def mkChunkyChainIlpIndex(g: SimpleGraph, c: Int) =
  val lambda = binBound(g, c)
  val b1 = binExclusivity(g, c, lambda)
  val b2 = binCapacity(g, c, lambda)
  val duv = g.edges.flatMap: e =>
    Seq(
      (0 until lambda)
        .map(j => s"${j + 1} ${x(j, g(e.from))} - ${j + 1} ${x(j, g(e.to))}")
        .mkString(" ", " + ", s" - ${z(e)} <= 0"),
      (0 until lambda)
        .map(j => s"${j + 1} ${x(j, g(e.to))} - ${j + 1} ${x(j, g(e.from))}")
        .mkString(" ", " + ", s" - ${z(e)} <= 0")
    )
  val le = g.edges.map(e => s"${z(e)} - $lambda ${y(e)} <= 1")
  val sym = breakSymmetries(g, c)
  val xs = (0 until lambda).flatMap(i => g.vertices.map(x(i, _)))
  val ys = g.edges.map(y)
  s"""${lpHeader(g, c)}
    |Minimize
    | ${g.edges.map(y).mkString(" + ")}
    |Subject To
    |${(b1 ++ b2 ++ duv ++ le ++ sym).mkString("\n")}
    |Binary\n ${(xs ++ ys).mkString(" ")}
    |End""".stripMargin

// ********************
// * maximizing (old) *
// ********************

def mkChunkyChainIlpMax(g: SimpleGraph, c: Int) =
  val lambda = binBound(g, c)
  val b1 = binExclusivity(g, c, lambda)
  val b2 = binCapacity(g, c, lambda)
  val e0 = for
    e @ Edge(from, to) <- g.edges
    se <- Seq(
      s" ${x(0, g(from))} - ${x(0, g(to))} + ${yj(0, e)} <= 1",
      s" ${x(0, g(to))} - ${x(0, g(from))} + ${yj(0, e)} <= 1"
    )
  yield se
  val ey = for
    e @ Edge(from, to) <- g.edges
    i <- 1 until lambda
    se <- Seq(
      s" ${x(i, g(from))} - ${x(i, g(to))} + ${yj(0, e)} <= 1",
      s" ${x(i, g(to))} - ${x(i, g(from))} + ${yj(0, e)} <= 1",
      s" ${x(i - 1, g(from))} - ${x(i, g(to))} + ${yj(1, e)} <= 1",
      s" ${x(i, g(to))} - ${x(i - 1, g(from))} + ${yj(1, e)} <= 1",
      s" ${x(i, g(from))} - ${x(i - 1, g(to))} + ${yj(2, e)} <= 1",
      s" ${x(i - 1, g(to))} - ${x(i, g(from))} + ${yj(2, e)} <= 1"
    )
  yield se
  val sym = breakSymmetries(g, c)
  val xs = (0 until lambda).flatMap(i => g.vertices.map(x(i, _)))
  s"""${lpHeader(g, c)}
    |Maximize
    |${g.edges.flatMap(e => (0 to 2).map(yj(_, e))).mkString(" ", " + ", "")}
    |Subject To
    |${(b1 ++ b2 ++ e0 ++ ey ++ sym).mkString("\n")}
    |Binary\n ${xs.mkString(" ")}
    |End""".stripMargin

// ********************
// * maximizing (new) *
// ********************

def mkChunkyChainIlpMax2(
    g: SimpleGraph,
    c: Int,
    useSymmetryConstraints: Boolean,
    useSecondaryObjective: Boolean
) =
  val lambda = binBound(g, c)
  val b1 = binExclusivity(g, c, lambda)
  val b2 = binCapacity(g, c, lambda)
  val (yu = yu, yv = yv) =
    shortEdgeConstraints(g, lambda, useSecondaryObjective)
  val sym = if useSymmetryConstraints then breakSymmetries(g, c) else List.empty
  val xs = for v <- g.vertices; i <- 0 until lambda yield x(i, v)
  val obj = for e <- g.edges; i <- 0 until lambda yield yj(i, e)
  s"""${lpHeader(g, c)}
    |Maximize
    |${obj.mkString(" ", " + ", "")}
    |Subject To
    |${(b1 ++ b2 ++ yu ++ yv ++ sym).mkString("\n")}
    |Binary\n ${xs.mkString(" ")}
    |End""".stripMargin

def shortEdgeConstraints(g: SimpleGraph, lambda: Int, sndObj: Boolean) =
  val s =
    if sndObj then (g.numberOfEdges + 2.0) / (g.numberOfEdges + 1.0)
    else 1
  val yu = for e <- g.edges; i <- 0 until lambda
  yield s" ${yj(i, e)} - $s ${x(i, g(e.from))} <= 0"
  val yv = for
    e <- g.edges
    y0 = s" ${yj(0, e)} - $s ${x(0, g(e.to))} - ${x(1, g(e.to))} <= 0"
    yi = (1 until lambda - 1).map: j =>
      s" ${yj(j, e)} - ${x(j - 1, g(e.to))} - $s ${x(j, g(e.to))} - ${x(j + 1, g(e.to))} <= 0"
    yl =
      s" ${yj(lambda - 1, e)} - ${x(lambda - 2, g(e.to))} - $s ${x(lambda - 1, g(e.to))} <= 0"
    res <- y0 +: yi :+ yl
  yield res
  (yu = yu, yv = yv)

// ********************
// * vertex cover ilp *
// ********************

def mkChunkyChainIlpVC(
    g: SimpleGraph,
    c: Int,
    // useSymmetryConstraints: Boolean,
    useSecondaryObjective: Boolean
) =
  val lambda = binBound(g, c)
  val vc = maximumDegreeGreedy(g)
  val b1c = for v <- g.vertices if vc(v.id)
  yield (0 until lambda).map(x(_, v)).mkString(" ", " + ", " = 1")
  val b1i = for v <- g.vertices if !vc(v.id)
  yield ((0 until lambda).map(x(_, v)) :+ s"x_r_${v.id}")
    .mkString(" ", " + ", " = 1")
  val b2 = binCapacity(g, c, lambda)
  val (yu = yu, yv = yv) =
    shortEdgeConstraints(g, lambda, useSecondaryObjective)
  val vi = for
    v <- g.vertices if !vc(v.id)
    v0 = v.neighbors
      .map(w => s"${x(0, g(w))} + ${x(1, g(w))}")
      .mkString(" ", " + ", s" - ${x(0, v)} >= 0")
    vi = (1 until lambda - 1).map: j =>
      v.neighbors
        .map(w => s"${x(j - 1, g(w))} + ${x(j, g(w))} + ${x(j + 1, g(w))}")
        .mkString(" ", " + ", s" - ${x(j, v)} >= 0")
    vl = v.neighbors
      .map(w => s"${x(lambda - 1, g(w))} + ${x(lambda, g(w))}")
      .mkString(" ", " + ", s" - ${x(lambda, v)} >= 0")
    res <- v0 +: vi :+ vl
  yield res
  val xs = for v <- g.vertices; i <- 0 until lambda yield x(i, v)
  val obj = for e <- g.edges; i <- 0 until lambda yield yj(i, e)
  s"""${lpHeader(g, c, vc)}
    |Maximize
    |${obj.mkString(" ", " + ", "")}
    |Subject To
    |${(b1c ++ b1i ++ b2 ++ yu ++ yv ++ vi).mkString("\n")}
    |Binary\n ${xs.mkString(" ")}
    |End""".stripMargin

def greedyIndependentCover(g: SimpleGraph) =
  val cover = mutable.BitSet.empty
  val covered = mutable.BitSet.empty
  val deleted = mutable.BitSet.empty
  val degrees = g.vertices.map(_.neighbors.size).toArray

  while covered.size < g.numberOfVertices do
    var i = -1
    var min = Integer.MAX_VALUE
    for j <- 0 until g.numberOfVertices if !deleted(j) && degrees(j) <= min do
      min = degrees(j)
      i = j

    for v <- g(i).neighbors if !deleted(v) do cover += v
    for u <- g(i).neighbors :+ i if !deleted(u) do
      for v <- g(u).neighbors if !deleted(v) do
        degrees(v) -= 1
        covered += v
    for u <- g(i).neighbors :+ i do deleted += u

  cover.toImmutable

def maximumDegreeGreedy(g: SimpleGraph) =
  val cover = mutable.BitSet.empty
  val covered = mutable.BitSet.empty
  val deleted = mutable.BitSet.empty
  val degrees = g.vertices.map(_.neighbors.size).toArray

  while covered.size < g.numberOfVertices do
    var i = -1
    var max = -1
    for j <- 0 until g.numberOfVertices if !deleted(j) && degrees(j) > max do
      max = degrees(j)
      i = j

    deleted += i
    cover += i
    covered += i
    for u <- g(i).neighbors if !deleted(u) do
      degrees(u) -= 1
      covered += u

  cover.toImmutable

def vertexCoverInequalities(g: SimpleGraph, lambda: Int) = ???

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

def parsePath(s: String) = os.FilePath(s) match
  case path: os.RelPath => os.pwd / path
  case path: os.SubPath => os.pwd / path
  case path: os.Path    => path

case class VertexAttrs(label: String)

case class Vertex(id: Int, neighbors: Seq[Int])
case class Edge(from: Int, to: Int)
case class SimpleGraph(vertices: IndexedSeq[Vertex]):
  if vertices.exists(_.neighbors.isEmpty) then sys.error("isolated vertex")
  if vertices.exists(v => v.neighbors.size != v.neighbors.distinct.size) then
    sys.error("multi edges")

  def apply(i: Int) = vertices(i)
  lazy val numberOfVertices = vertices.size
  lazy val numberOfEdges = vertices.map(_.neighbors.size).sum / 2
  lazy val edges = for
    u <- vertices
    v <- u.neighbors
    if v > u.id
  yield Edge(u.id, v)
