// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains
package draw

import chunkychains.core.{ClusterGraph, SimpleGraph}, SimpleGraph.Edge
import ChainEmbedding.*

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
/* long edge are not part of `base` */
case class ChainEmbedding(
    base: ClusterGraph,
    top: IndexedSeq[Int],
    bottom: IndexedSeq[Int],
    intermediate: IndexedSeq[(left: IndexedSeq[Int], right: IndexedSeq[Int])],
    tracks: IndexedSeq[Seq[Track]] = IndexedSeq.empty,
    longEdges: Seq[Edge] = Seq.empty
):
  export base.{productElementNames => _, productIterator => _, *}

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
    buf.wrap
  end embedded

  def edgesToNextOrdered(clusterId: Int) =
    edgesToNextCluster(clusterId).sortBy: edge =>
      val (from, to) = (embedded(edge.from), embedded(edge.to))
      val (top, bot) =
        if from.cluster < to.cluster then from -> to else to -> from
      (top.side, -top.index, bot.side, bot.index)

  def edgesAtVertexOrdered(vtx: Int) =
    val EmbeddedVertex(clusterId, side, i) = embedded(vtx)
    vertices(vtx).neighbors
      .map(Edge(vtx, _))
      .sortBy: edge =>
        side -> embedded(edge.to) match
          case (LR.Left, EmbeddedVertex(`clusterId`, LR.Left, j)) if j < i =>
            0 -> -j
          case (LR.Left, to) if to.cluster < clusterId =>
            1 + to.side.ordinal -> -to.index
          case (LR.Left, EmbeddedVertex(`clusterId`, LR.Right, j)) =>
            3 -> -j
          case (LR.Left, to) if to.cluster > clusterId =>
            5 - to.side.ordinal -> -to.index
          case (LR.Left, EmbeddedVertex(`clusterId`, LR.Left, j)) if j > i =>
            6 -> -j

          case (LR.Right, EmbeddedVertex(`clusterId`, LR.Right, j)) if j < i =>
            0 -> -j
          case (LR.Right, to) if to.cluster > clusterId =>
            2 - to.side.ordinal -> -to.index
          case (LR.Right, EmbeddedVertex(`clusterId`, LR.Left, j)) =>
            3 -> -j
          case (LR.Right, to) if to.cluster < clusterId =>
            4 + to.side.ordinal -> -to.index
          case (LR.Right, EmbeddedVertex(`clusterId`, LR.Right, j)) if j > i =>
            6 -> -j

          case (_, vtx) => sys.error(s"unreachable case: $side, $vtx")
  end edgesAtVertexOrdered

  def group(clusterId: Int, side: LR) = clusterId -> side match
    case (0, _)                              => if side == LR.Right then top else IndexedSeq.empty
    case (i, _) if i == numberOfClusters - 1 =>
      if side == LR.Left then bottom else IndexedSeq.empty
    case (i, LR.Left)  => intermediate(i - 1).left
    case (i, LR.Right) => intermediate(i - 1).right

  def outbed(v: EmbeddedVertex) = group(v.cluster, v.side)(v.index)

  def sizeOfTopGroup(clusterId: Int) =
    if clusterId == 0 then 0 else edgesToNextCluster(clusterId - 1).length
  def sizeOfBottomGroup(clusterId: Int) =
    if clusterId == numberOfClusters - 1 then 0
    else edgesToNextCluster(clusterId).length

  def withPseudoTracks = this.copy(tracks = ChainEmbedding.pseudoTracksSorted(this))
end ChainEmbedding

object ChainEmbedding:
  case class EmbeddedVertex(cluster: Int, side: LR, index: Int)

  def pseudoTracksSorted(emb: ChainEmbedding) =
    for cid <- 0 until emb.numberOfClusters - 1
    yield for
      e <- emb.edgesToNextOrdered(cid)
      Edge(from, to) = if emb.base.cluster(e.from) == cid then e else e.flipped
    yield PseudoTrack(from, cid, to)

  trait Track:
    def fromVertices: Set[Int]
    def toVertices: Set[Int]
    def fromCluster: Int

  case class ConcentrationPoint(
      fromVertices: Set[Int],
      fromCluster: Int,
      toVertices: Set[Int]
  ) extends Track

  object ConcentrationPoint:
    def apply(fromV: collection.BitSet, cid: Int, toV: collection.BitSet) =
      new ConcentrationPoint(Set.fromSpecific(fromV), cid, Set.fromSpecific(toV))

  case class PseudoTrack(from: Int, fromCluster: Int, to: Int) extends Track:
    override def fromVertices = Set(from)
    override def toVertices = Set(to)
end ChainEmbedding
