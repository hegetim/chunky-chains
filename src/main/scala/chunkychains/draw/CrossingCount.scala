// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.draw

/** Counts crossings of the local straight-chord incidence model used by Crossings. */
object CrossingCount:
  private enum Item:
    case Vertex(id: Int)
    case Gate(transition: Int, index: Int)
  import Item.*

  def apply(emb: ChainEmbedding): Long =
    require(emb.numberOfClusters >= 2)
    require(emb.tracks.size == emb.numberOfClusters - 1, "expected tracks for every transition")
    var total = 0L
    for cid <- 0 until emb.numberOfClusters do
      def gate(t: Int): IndexedSeq[Item] =
        val indices = emb.tracks(t).indices
        (if t % 2 == 0 then indices else indices.reverse).map(i => Gate(t, i))
      val incoming = if cid > 0 then gate(cid - 1) else IndexedSeq.empty
      val outgoing = if cid < emb.numberOfClusters - 1 then gate(cid) else IndexedSeq.empty
      val vertices: IndexedSeq[Item] =
        if cid == 0 then emb.top.map(Vertex(_))
        else if cid == emb.numberOfClusters - 1 then
          (if cid % 2 == 0 then emb.bottom else emb.bottom.reverse).map(Vertex(_))
        else IndexedSeq.empty
      val order =
        if cid == 0 then vertices ++ outgoing
        else if cid == emb.numberOfClusters - 1 then incoming ++ vertices
        else
          val (left, right) = emb.intermediate(cid - 1)
          if cid % 2 == 0 then incoming ++ left.map(Vertex(_)) ++ outgoing ++ right.map(Vertex(_))
          else incoming ++ right.reverse.map(Vertex(_)) ++ outgoing ++ left.reverse.map(Vertex(_))
      val pos = order.zipWithIndex.toMap
      require(pos.size == order.size, "duplicate item in embedding")
      val edges =
        (if cid > 0 then
           emb
             .tracks(cid - 1)
             .zipWithIndex
             .flatMap((t, i) => t.toVertices.toSeq.map(v => Gate(cid - 1, i) -> Vertex(v)))
         else Seq.empty) ++
          emb.edgesInCluster(cid).map(e => Vertex(e.from) -> Vertex(e.to)) ++
          (if cid < emb.numberOfClusters - 1 then
             emb
               .tracks(cid)
               .zipWithIndex
               .flatMap((t, i) => t.fromVertices.toSeq.map(v => Vertex(v) -> Gate(cid, i)))
           else Seq.empty)
      for ((a, b), i) <- edges.zipWithIndex; (c, d) <- edges.drop(i + 1) do
        if Set(a, b, c, d).size == 4 then
          val (x, y) = (pos(a) min pos(b), pos(a) max pos(b))
          if (x < pos(c) && pos(c) < y) != (x < pos(d) && pos(d) < y) then total += 1
    end for
    total
  end apply
end CrossingCount
