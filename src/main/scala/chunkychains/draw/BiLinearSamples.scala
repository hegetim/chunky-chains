package chunkychains.draw

import chunkychains.core.SimpleGraph, SimpleGraph.{Edge, Vertex}
import PearlChainSamples.{aconetBase, aconetLabels}
import scalatags.Text.implicits.*, scalatags.Text.svgTags.{attr => _, *},
  scalatags.Text.svgAttrs.*

object BiLinearSamples:
  def enumerateLabels(emb: BiLinearEmbedding) =
    (0 until emb.numberOfVertices).map(_.toString)

  val simple = BiLinearEmbedding(
    base = SimpleGraph:
      IndexedSeq(
        Vertex(0, Seq(1, 2)),
        Vertex(1, Seq(0)),
        Vertex(2, Seq(0, 6, 7)),
        Vertex(3, Seq(5)),
        Vertex(4, Seq(7)),
        Vertex(5, Seq(3, 6)),
        Vertex(6, Seq(5, 2)),
        Vertex(7, Seq(4, 2))
      )
    ,
    order = IndexedSeq(0, 4, 1, 5, 2, 6, 3, 7)
  )

  val aconet = BiLinearEmbedding(
    base = aconetBase,
    order = IndexedSeq(5, 8, 9, 11, 12, 6, 10, 13, 14, 15, 16, 1, 2, 3, 4, 7,
      22, 0, 17, 18, 19, 20, 21)
  )

  @main def drawBiLinearSamples =
    os.write.over(
      os.pwd / "bi-linear_simple.svg",
      BiLinearDrawing
        .withDefauls(simple, enumerateLabels(simple))
        .mkSvg
        .toString
    )
    os.write.over(
      os.pwd / "bi-linear_aconet.svg",
      BiLinearDrawing.withDefauls(aconet, aconetLabels).mkSvg.toString
    )
  end drawBiLinearSamples
end BiLinearSamples
