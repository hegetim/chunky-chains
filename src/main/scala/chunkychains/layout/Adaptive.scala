package chunkychains
package layout

import core.SimpleGraph, SimpleGraph.{Edge, GraphBuffer, options}
import core.ConnectedComponent
import collection.mutable

class Adaptive private[Adaptive] (
    graph: SimpleGraph,
    f: IndexedSeq[Int],
    bw: Int,
    capacity: Int,
    seed: Long,
    rec: (g: SimpleGraph, seed: Long) => Adaptive
):
  val inverted = Adaptive.inverted(f)

  def isCritical(e: Edge) = (f(e.from) - f(e.to)).abs == bw

  def randomCritEdge() =
    val rnd = util.Random(seed)
    rnd.shuffle(graph.edges).find(isCritical).get

  def quality = OrderedCC(graph, capacity, inverted).objVal

  // todo intermediate result might be better than the final solution :(
  // see topozoo -> Marnet c=3
  def ccOrder(): IndexedSeq[Int] =
    println(s"processing part with m=${graph.numberOfEdges} and q=$quality")
    if quality >= graph.numberOfEdges then inverted
    else
      val buf = GraphBuffer(graph)
      buf -= randomCritEdge()
      ConnectedComponent.splitIntoComponents(
        buf.mkGraphUnsafe(options.withNoMultiEdges)
      ) match
        case Seq()    => sys.error("a graph must have at least one component")
        case Seq(one) => rec(one.asGraph, util.Random(seed).nextLong()).ccOrder()
        // Adaptive.useNCHC(one.asGraph, capacity, util.Random(seed).nextLong()).ccOrder()
        case more =>
          val rnd = util.Random(seed)
          val ord = mutable.ArrayBuffer.empty[Int]
          for cc <- more do
            val partOrder =
              if cc.asGraph.numberOfVertices <= 1 then IndexedSeq(0)
              else rec(cc.asGraph, rnd.nextLong()).ccOrder()
              // Adaptive.useNCHC(cc.asGraph, capacity, rnd.nextLong()).ccOrder()
            ord ++= partOrder.map(cc.formerly)
          ord.toIndexedSeq
      end match
    end if
  end ccOrder

end Adaptive

object Adaptive:
  def useNCHC(graph: SimpleGraph, c: Int, seed: Long): Adaptive =
    val nchc = NodeCentroidHillClimbing(graph)
    val bw = nchc.run().bw
    Adaptive(graph, nchc.coloring, bw, c, seed, useNCHC(_, c, _))

  def useCMK(graph: SimpleGraph, c: Int, seed: Long): Adaptive =
    val cmk = CuthillMcKee.bruteForceStart(graph)
    Adaptive(graph, inverted(cmk.order), cmk.bandwidth, c, seed, useCMK(_, c, _))

  def usePCA(graph: SimpleGraph, c: Int, seed: Long): Adaptive =
    val pca = OrderedCC.pcaOrder(graph)
    val bw = SimpleGraph.bandwidth(graph, pca)
    Adaptive(graph, inverted(pca), bw, c, seed, usePCA(_, c, _))

  def useBFS(graph: SimpleGraph, c: Int, seed: Long): Adaptive =
    val bfs = OrderedCC.bfsOrder(graph)
    val bw = SimpleGraph.bandwidth(graph, bfs)
    Adaptive(graph, inverted(bfs), bw, c, seed, useBFS(_, c, _))

  def inverted(f: IndexedSeq[Int]) =
    val res = Array.fill(f.length)(-1)
    for (i, j) <- f.zipWithIndex do res(i) = j
    res.wrap
end Adaptive

// @main def adaptiveHeuristic(gmlPath: os.Path, c: Int) =
//   val graph = GraphIO.readGml(gmlPath.toIO).graph
//   val order = Adaptive.useNCHC(graph, c, 0x99c0ffee).ccOrder()
//   val res = OrderedCC(graph, c, order)
//   println(s"obj=${res.objVal}")
