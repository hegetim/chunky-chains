// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.draw

import chunkychains.core.SimpleGraph, SimpleGraph.Vertex

object BiLinearSamples:
  def enumerateLabels(emb: BiLinearEmbedding) =
    (0 until emb.numberOfVertices).map(_.toString)

  val aconetBase = SimpleGraph:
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

  val aconetLabels = IndexedSeq(
    "Eisenstadt",
    "St. Polten",
    "Graz2",
    "Leoben",
    "Vienna2",
    "GEANT",
    "Krems",
    "Vienna1",
    "Level3",
    "VIX",
    "None",
    "SANET",
    "CESNET",
    "Klagenfurt2",
    "Graz1",
    "Linz1",
    "Linz2",
    "Salzburg1",
    "Salzburg2",
    "Innsbruck1",
    "Innsbruck2",
    "Dornbirn",
    "Klagenfurt1"
  )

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
