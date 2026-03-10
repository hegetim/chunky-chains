package chunkychains

import SimpleGraph.Vertex
import scalatags.DataConverters.*, scalatags.Text.all.*,
  scalatags.Text.svgTags.*, scalatags.Text.svgAttrs.*

object PearlChainSamples:
  val simpleCycle = CCEmbedding(
    ClusterGraph(
      base = SimpleGraph(
        IndexedSeq(
          Vertex(0, Seq(7, 1)),
          Vertex(1, Seq(0, 2)),
          Vertex(2, Seq(1, 3)),
          Vertex(3, Seq(2, 4)),
          Vertex(4, Seq(3, 5)),
          Vertex(5, Seq(4, 6)),
          Vertex(6, Seq(5, 7)),
          Vertex(7, Seq(6, 0))
        )
      ),
      vtx2cluster = IndexedSeq(0, 0, 1, 1, 2, 1, 1, 1)
    ),
    top = IndexedSeq(0, 1),
    bottom = IndexedSeq(4),
    intermediate = IndexedSeq(
      (left = IndexedSeq(2, 3), right = IndexedSeq(5, 6, 7))
    )
  )

  val aconet = CCEmbedding(
    base = ClusterGraph(
      base = SimpleGraph(
        IndexedSeq(
          Vertex(0, Seq(4, 7)),
          Vertex(1, Seq(6, 7)),
          Vertex(2, Seq(14)),
          Vertex(3, Seq(14)),
          Vertex(4, Seq(0, 6, 13, 14, 15, 18, 19)),
          Vertex(5, Seq(10)),
          Vertex(6, Seq(1, 4)),
          Vertex(7, Seq(0, 1, 10, 16, 17, 22)),
          Vertex(8, Seq(10)),
          Vertex(9, Seq(10)),
          Vertex(10, Seq(5, 7, 8, 9, 11, 12)),
          Vertex(11, Seq(10)),
          Vertex(12, Seq(10)),
          Vertex(13, Seq(4, 22)),
          Vertex(14, Seq(2, 3, 4)),
          Vertex(15, Seq(4, 16)),
          Vertex(16, Seq(7, 15)),
          Vertex(17, Seq(7, 18)),
          Vertex(18, Seq(4, 17)),
          Vertex(19, Seq(4, 20, 21)),
          Vertex(20, Seq(19)),
          Vertex(21, Seq(19)),
          Vertex(22, Seq(7, 13))
        )
      ),
      vtx2cluster = IndexedSeq(3, 2, 5, 5, 3, 0, 2, 2, 0, 0, 1, 1, 1, 4, 4, 2,
        1, 3, 4, 4, 5, 5, 3)
    ),
    top = IndexedSeq(9, 8, 5),
    bottom = IndexedSeq(21, 20, 3, 2),
    intermediate = IndexedSeq(
      (left = IndexedSeq(12, 16), right = IndexedSeq(11, 10)),
      (left = IndexedSeq(15, 7), right = IndexedSeq(6, 1)),
      (left = IndexedSeq(0, 17), right = IndexedSeq(22, 4)),
      (left = IndexedSeq(18, 19), right = IndexedSeq(14, 13))
    )
  )

  def draw(emb: CCEmbedding) =
    val cfg = PearlChainDrawing.Config(
      gateAngle = Math.PI / 3,
      edgeGap = 10,
      nodeGap = 4,
      clusterGap = 20,
      nodeStrokeWidth = 4,
      nodeStroke = "#ff7f00",
      edgeStrokeWidth = 1,
      edgeStroke = "#ffffff"
    )
    val drawer = PearlChainDrawing(cfg)(emb)
    val r = drawer.radius
    svg(
      viewBox := s"-${r * 1.2} -${r * 0.2} ${r * 2.4} ${r * 0.4 + (2 * r + cfg.clusterGap) * emb.numberOfClusters}",
      drawer.mkFragments
    )
  end draw

  @main def drawPearlChainSamples =
    os.write.over(os.pwd / "pearl-chain_cycle.svg", draw(simpleCycle).toString)
    os.write.over(os.pwd / "pearl-chain_aconet.svg", draw(aconet).toString)
end PearlChainSamples
