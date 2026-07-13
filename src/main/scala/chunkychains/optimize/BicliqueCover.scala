package chunkychains
package optimize

import core.SimpleGraph, SimpleGraph.{AdjacencyMatrix, GraphBuffer, Vertex}
import scala.collection.BitSet

object BicliqueCover:
  private def x(i: Int, u: Vertex, v: Vertex) =
    variable.int(s"x${i}_${u.id}_${v.id}") between 0 and 1
  private def y1(i: Int, u: Vertex) = variable.int(s"y1_${i}_${u.id}") between 0 and 1
  private def y2(i: Int, u: Vertex) = variable.int(s"y2_${i}_${u.id}") between 0 and 1
  private def z(i: Int) = variable.int(s"z_${i}") between 0 and 1

  private def arcs(g: SimpleGraph) =
    g.edges.flatMap(e => Seq((g(e.from), g(e.to)), (g(e.to), g(e.from))))

  def apply(graph: core.SimpleGraph, solver: ORTools.MilpSolver = ORTools.MilpSolver.`CP-SAT`) =
    val bip = SimpleGraph.bipartition(graph).fold(sys.error("Graph is not bipartite"))(identity)
    if bip.size == 1 then Some(Seq(Biclique(bip, BitSet(0 until graph.numberOfVertices*) diff bip)))
    else milp(graph, bip.size, solver)
  end apply

  private def milp(g: SimpleGraph, k: Int, solver: ORTools.MilpSolver) =
    val a = AdjacencyMatrix(g)
    val constraints = collection.mutable.ArrayBuffer.empty[Constraint]
    for i <- 0 until k; (u, v) <- arcs(g) do
      constraints += x(i, u, v) <= y1(i, u)
      constraints += x(i, u, v) <= y2(i, v)
    for i <- 0 until k; u <- g.vertices do constraints += y1(i, u) + y2(i, u) <= z(i)
    for (u, v) <- g.edges.map(e => (g(e.from), g(e.to))) do
      constraints += (0 until k)
        .map(i => x(i, u, v) + x(i, v, u))
        .fold(LinearExpr(0.0))(_ + _) >= LinearExpr(1.0)
    for u <- g.vertices; v <- g.vertices if u.id != v.id && !a(u, v); i <- 0 until k do
      constraints += y1(i, u) + y2(i, v) <= z(i)
      constraints += y1(i, v) + y2(i, u) <= z(i)
    val objective = (0 until k).map(z).fold(LinearExpr(0.0))(_ + _)
    for solution <- ORTools.solveMilp(objective, constraints.toSeq, maximize = false, use = solver)
    yield mkCover(g, k, solution)
  end milp

  case class Biclique(a: BitSet, b: BitSet)

  private def mkCover(g: SimpleGraph, k: Int, sol: ORTools.MilpSolution) =
    val res = collection.mutable.ArrayBuffer.empty[Biclique]
    for i <- 0 until k if sol(s"z_${i}") == 1 do
      val (a, b) = (collection.mutable.BitSet.empty, collection.mutable.BitSet.empty)
      for v <- g.vertices do
        if sol(s"y1_${i}_${v.id}") == 1 then a += v.id
        if sol(s"y2_${i}_${v.id}") == 1 then b += v.id
      res += Biclique(a.toImmutable, b.toImmutable)
    res.toSeq

  object Biclique:
    def checkAll(g: SimpleGraph, bcs: Seq[Biclique]) =
      val a = AdjacencyMatrix(g)
      for bc <- bcs; u <- bc.a; v <- bc.b do assert(a(u, v), s"edge $u -> $v not in graph")

  @main def testBicliqueCover() =
    val rand = util.Random(12345678)
    val (a, b) = (10, 10)
    val forbidden =
      val (fa, fb) = (rand.nextInt(a), rand.nextInt(b) + a)
      if fa < fb then fa -> fb else fb -> fa
    println(s"[DEBG] $forbidden")
    val buf = GraphBuffer.reserve(a + b)
    for u <- 0 until a; v <- a until a + b if (u, v) != forbidden do buf += u -> v
    println(buf.mkGraph.show)
    val res = BicliqueCover(buf.mkGraph)
    res.foreach(Biclique.checkAll(buf.mkGraph, _))
    println(res)
  end testBicliqueCover

  @main def coverFromFile(path: os.Path) =
    val in = GraphIO.readGv(path)
    val res = BicliqueCover(in.simpleGraph)
    res.foreach(Biclique.checkAll(in.simpleGraph, _))
    println(res)

end BicliqueCover
