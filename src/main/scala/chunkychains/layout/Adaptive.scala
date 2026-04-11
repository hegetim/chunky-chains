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
    seed: Long
):
  def isCritical(e: Edge) = (f(e.from) - f(e.to)).abs == bw

  def randomCritEdge() =
    val rnd = util.Random(seed)
    rnd.shuffle(graph.edges).find(isCritical).get

  val inverted =
    val res = Array.fill(f.length)(-1)
    for (i, j) <- f.zipWithIndex do res(i) = j
    res.toIndexedSeq

  def quality = OrderedCC(graph, capacity, inverted).objVal

  // todo intermediate result might be better than the final solution :(
  // see topozoo -> Marnet c=3
  def ccOrder(): IndexedSeq[Int] =
    // println(s"processing part with m=${graph.numberOfEdges} and q=$quality")
    if quality >= graph.numberOfEdges then inverted
    else
      val buf = GraphBuffer(graph)
      buf -= randomCritEdge()
      ConnectedComponent.splitIntoComponents(
        buf.mkGraphUnsafe(options.withNoMultiEdges)
      ) match
        case Seq()    => sys.error("a graph must have at least one component")
        case Seq(one) =>
          Adaptive
            .useNCHC(one.asGraph, capacity, util.Random(seed).nextLong())
            .ccOrder()
        case more =>
          val rnd = util.Random(seed)
          val ord = mutable.ArrayBuffer.empty[Int]
          for cc <- more do
            val partOrder =
              if cc.asGraph.numberOfVertices <= 1 then IndexedSeq(0)
              else
                Adaptive.useNCHC(cc.asGraph, capacity, rnd.nextLong()).ccOrder()
            ord ++= partOrder.map(cc.formerly)
          ord.toIndexedSeq
      end match
    end if
  end ccOrder

end Adaptive

object Adaptive:
  def useNCHC(graph: SimpleGraph, c: Int, seed: Long) =
    val nchc = NodeCentroidHillClimbing(graph)
    val bw = nchc.run().bw
    Adaptive(graph, nchc.coloring, bw, c, seed)

// @main def adaptiveHeuristic(gmlPath: os.Path, c: Int) =
//   val graph = GraphIO.readGml(gmlPath.toIO).graph
//   val order = Adaptive.useNCHC(graph, c, 0x99c0ffee).ccOrder()
//   val res = OrderedCC(graph, c, order)
//   println(s"obj=${res.objVal}")
