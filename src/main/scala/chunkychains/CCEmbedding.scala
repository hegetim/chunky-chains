package chunkychains

import chunkychains.CCEmbedding.*
import chunkychains.SimpleGraph.Edge

/* clusters are ccw-ordered */
/*     3 2
 * L 4     1    top
 *   5     0
 *     . .
 *    0   2
 * L 1     1 R  intermediate
 *    2   0
 *     . .
 *   0     5
 * L 1     4    bottom
 *     2 3
 */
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

  def edgestoNextOrdered(clusterId: Int) =
    edgesToNextCluster(clusterId).sortBy: edge =>
      val (from, to) = (embedded(edge.from), embedded(edge.to))
      val (top, bot) =
        if from.cluster < to.cluster then from -> to else to -> from
      (top.side, -top.index, bot.side, -bot.index)

  def outbed(v: EmbeddedVertex) = v match
    case EmbeddedVertex(0, _, index) => top(index)
    case EmbeddedVertex(inCluster, _, index)
        if inCluster == numberOfClusters - 1 =>
      bottom(index)
    case EmbeddedVertex(inCluster, LR.Left, index) =>
      intermediate(inCluster - 1).left(index)
    case EmbeddedVertex(inCluster, LR.Right, index) =>
      intermediate(inCluster - 1).right(index)

end CCEmbedding

object CCEmbedding:
  enum LR derives Ordering { case Left, Right }
  case class EmbeddedVertex(cluster: Int, side: LR, index: Int)
