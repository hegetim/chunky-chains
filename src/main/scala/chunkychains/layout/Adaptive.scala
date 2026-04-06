package chunkychains
package layout

import core.SimpleGraph, SimpleGraph.{Edge, GraphBuffer, options}
import core.ConnectedComponent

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

  def ccOrder(): IndexedSeq[Int] =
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
            .useNCHC(graph, capacity, util.Random(seed).nextLong())
            .ccOrder()
        case more =>
          // todo handle connected components separately
          // todo reassemble a meaningful solution
          ???
      end match

end Adaptive

object Adaptive:
  def useNCHC(graph: SimpleGraph, c: Int, seed: Long) =
    val nchc = NodeCentroidHillClimbing(graph)
    val bw = nchc.run().bw
    Adaptive(graph, nchc.coloring, bw, c, seed)
