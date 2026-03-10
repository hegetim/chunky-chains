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

  def draw(emb: CCEmbedding) =
    val cfg = PearlChainDrawing.Config(
      gateAngle = Math.PI / 3,
      edgeGap = 10,
      nodeGap = 2,
      clusterGap = 20,
      nodeStrokeWidth = 8,
      nodeStroke = "#ff7f00",
      edgeStrokeWidth = 2,
      edgeStroke = "#ffffff"
    )
    val drawer = PearlChainDrawing(cfg)(emb)
    svg(viewBox := "-100 -20 200 600", drawer.mkFragments)
  end draw

  @main def drawPearlChainSamples =
    os.write.over(os.pwd / "pearl-chain_cycle.svg", draw(simpleCycle).toString)
end PearlChainSamples
