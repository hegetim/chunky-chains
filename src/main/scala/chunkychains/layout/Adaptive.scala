// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package layout

import core.{SimpleGraph, Subgraph}, SimpleGraph.{Edge, GraphBuffer}
import Adaptive.pickAtRandom

import collection.mutable, annotation.tailrec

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

  def critEdgeDeg() =
    graph.edges.maxBy: e =>
      val ebw = (f(e.from) - f(e.to)).abs
      val (fd, td) = graph(e.from).degree -> graph(e.to).degree
      ebw -> (fd - 1) * (td - 1)

  def edgeScore(e: Edge) =
    val ebw = (f(e.from) - f(e.to)).abs
    val (fd, td) = graph(e.from).degree -> graph(e.to).degree
    ebw * ebw + (fd - 1) * (td - 1)

  def pickGoodEdge() =
    val rnd = util.Random(seed)
    val sum = graph.edges.map(edgeScore).sum
    pickAtRandom(graph.edges, rnd, edgeScore(_).toDouble / sum)

  def quality = OrderedCC(graph, capacity, inverted).objVal

  // todo intermediate result might be better than the final solution :(
  // see topozoo -> Marnet c=3
  def ccOrder(): IndexedSeq[Int] =
    // println(s"processing part with m=${graph.numberOfEdges} and q=$quality")
    if quality >= graph.numberOfEdges then inverted
    else
      val buf = GraphBuffer(graph)
      // buf -= randomCritEdge()
      // buf -= pickGoodEdge()
      buf -= critEdgeDeg()
      Subgraph.splitIntoComponents(buf.mkGraph) match
        case Seq()    => sys.error("a graph must have at least one component")
        case Seq(one) => rec(one.asGraph, util.Random(seed).nextLong()).ccOrder()
        case more     =>
          val rnd = util.Random(seed)
          val ord = mutable.ArrayBuffer.empty[Int]
          for cc <- more do
            val partOrder =
              if cc.asGraph.numberOfVertices <= 1 then IndexedSeq(0)
              else rec(cc.asGraph, rnd.nextLong()).ccOrder()
            ord ++= partOrder.map(cc.formerly)
          ord.toIndexedSeq
      end match
    end if
  end ccOrder

  def safeStart(): IndexedSeq[Int] =
    Subgraph.splitIntoComponents(graph) match
      case Seq() => sys.error("a graph must have at least one component")
      case Seq(one) if one.asGraph.numberOfVertices == 1 => IndexedSeq(one.formerly(0))
      case Seq(one) => rec(one.asGraph, util.Random(seed).nextLong()).ccOrder()
      case more     =>
        val rnd = util.Random(seed)
        val ord = mutable.ArrayBuffer.empty[Int]
        for cc <- more do
          val partOrder =
            if cc.asGraph.numberOfVertices <= 1 then IndexedSeq(0)
            else rec(cc.asGraph, rnd.nextLong()).ccOrder()
          ord ++= partOrder.map(cc.formerly)
        ord.toIndexedSeq
    end match
  end safeStart

end Adaptive

object Adaptive:
  def useNCHC(graph: SimpleGraph, c: Int, seed: Long): Adaptive =
    val nchc = NodeCentroidHillClimbing(graph)
    val bw = nchc.run().bw
    Adaptive(graph, nchc.coloring, bw, c, seed, useNCHC(_, c, _))

  def safeStartNCHC(graph: SimpleGraph, c: Int, seed: Long): Adaptive =
    graph.assertNonEmpty
    val pseudoOrder = 0 until graph.numberOfVertices
    val bw = SimpleGraph.bandwidth(graph, pseudoOrder)
    Adaptive(graph, pseudoOrder, bw, c, seed, useNCHC(_, c, _))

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

  def pickAtRandom[T](ts: Seq[T], rnd: util.Random, p: T => Double): T =
    val r = rnd.nextDouble()
    @tailrec def go(cumul: Double, rem: Seq[T]): T = rem match
      case t +: next =>
        val cc = cumul + p(t)
        if r < cc then t else go(cc, next)
      case _ => ts.last
    go(0, ts)

end Adaptive
