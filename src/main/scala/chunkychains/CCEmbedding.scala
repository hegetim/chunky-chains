package chunkychains

import chunkychains.CCEmbedding.*
import chunkychains.SimpleGraph.Edge

class CCEmbedding(
    base: ClusterGraph,
    top: IndexedSeq[Int],
    bottom: IndexedSeq[Int],
    intermediate: IndexedSeq[(left: IndexedSeq[Int], right: IndexedSeq[Int])]
):
  export base.*

  lazy val embedded: IndexedSeq[EmbeddedVertex] =
    val buf = Array.fill(numberOfVertices)(EmbeddedVertex(-1, LR.Left, -1))
    top.zipWithIndex.foreach: (v, i) =>
      buf(v) = EmbeddedVertex(0, LR.Left, i)
    bottom.zipWithIndex.foreach: (v, i) =>
      buf(v) = EmbeddedVertex(numberOfClusters - 1, LR.Right, i)
    intermediate.zipWithIndex.foreach:
      case ((left, right), c) =>
        left.zipWithIndex.foreach: (v, i) =>
          buf(v) = EmbeddedVertex(c + 1, LR.Left, i)
        right.zipWithIndex.foreach: (v, i) =>
          buf(v) = EmbeddedVertex(c + 1, LR.Right, i)
    buf
  end embedded

  def apply(v: EmbeddedVertex) = v match
    case EmbeddedVertex(0, _, index) => top(index)
    case EmbeddedVertex(inCluster, _, index)
        if inCluster == numberOfClusters - 1 =>
      bottom(index)
    case EmbeddedVertex(inCluster, LR.Left, index) =>
      intermediate(inCluster - 1).left(index)
    case EmbeddedVertex(inCluster, LR.Right, index) =>
      intermediate(inCluster - 1).right(index)

  def lowerThan(a: Edge, b: Edge) =
    val (aTop, aBot) =
      if cluster(a.from) < cluster(a.to) then embedded(a.from) -> embedded(a.to)
      else embedded(a.to) -> embedded(a.from)
    val (bTop, bBot) =
      if cluster(b.from) < cluster(b.to) then embedded(b.from) -> embedded(b.to)
      else embedded(b.to) -> embedded(b.from)
    require(aTop.cluster == bTop.cluster && aBot.cluster == bBot.cluster)

    // todo: continue here...
  end lowerThan

end CCEmbedding

object CCEmbedding:
  enum LR { case Left, Right }
  case class EmbeddedVertex(cluster: Int, side: LR, index: Int)
