package chunkychains
package draw

import core.{ClusterGraph, SimpleGraph}, SimpleGraph.{Edge, Vertex}
import layout.{ConGreedy, NodeCentroidHillClimbing, OrderedCC}
import scalatags.Text.implicits.*, scalatags.Text.svgTags.{attr => _, *},
  scalatags.Text.svgAttrs.*

object PearlChainSamples:
  def enumerateLabels(emb: PearlChainEmbedding) =
    (0 until emb.numberOfVertices).map(_.toString)

  val simpleCycle = PearlChainEmbedding(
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
    ),
    longEdges = Seq()
  )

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

  val aconetClusters = ClusterGraph(
    base = aconetBase,
    vtx2cluster = IndexedSeq(3, 2, 5, 5, 3, 0, 2, 2, 0, 0, 1, 1, 1, 4, 4, 2, 1,
      3, 4, 4, 5, 5, 3)
  )

  val aconetLongEdges = Seq(Edge(2, 7), Edge(4, 10), Edge(7, 20))

  val aconet = PearlChainEmbedding(
    base = aconetClusters,
    top = IndexedSeq(9, 8, 5),
    bottom = IndexedSeq(21, 20, 3, 2),
    intermediate = IndexedSeq(
      (left = IndexedSeq(12, 16), right = IndexedSeq(11, 10)),
      (left = IndexedSeq(15, 7), right = IndexedSeq(6, 1)),
      (left = IndexedSeq(0, 17), right = IndexedSeq(22, 4)),
      (left = IndexedSeq(18, 19), right = IndexedSeq(14, 13))
    ),
    longEdges = aconetLongEdges
  )

  def aconetConGreedy =
    ConGreedy(aconetClusters).mkPCEmbedding.copy(longEdges = aconetLongEdges)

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

  def draw(emb: PearlChainEmbedding, labels: IndexedSeq[String]) =
    PearlChainDrawing.withDefaults(emb, labels).mkSvg
  end draw

  @main def drawPearlChainSamples =
    os.write.over(
      os.pwd / "pearl-chain_cycle.svg",
      draw(simpleCycle, enumerateLabels(simpleCycle)).toString
    )
    os.write.over(
      os.pwd / "pearl-chain_aconet.svg",
      draw(aconet, aconetLabels).toString
    )
    os.write.over(
      os.pwd / "pearl-chain_aconet_some-path.svg",
      PearlChainDrawing
        .withDefaults(
          identity,
          PearlChainStyles.highlightPath(Seq(5, 10, 7, 0, 4, 14, 3), _)
        )(aconet, aconetLabels)
        .mkSvg
        .toString
    )
    os.write.over(
      os.pwd / "pearl-chain_aconet_congreedy.svg",
      draw(aconetConGreedy, aconetLabels).toString
    )
  end drawPearlChainSamples

  @main def drawPearlChainFromFile(file: os.Path, c: Int) =
    val (graph, attrs) = GraphIO.readGml(file.toIO)
    // val labels =
    //   val res = Array.fill(graph.numberOfVertices)("")
    //   attrs.foreach((v, attr) => res(v) = attr.label)
    //   res
    val order = NodeCentroidHillClimbing(graph).run().order
    val (binSizes = binSizes) = OrderedCC(graph, c, order)
    println(binSizes.mkString("binSizes=[", ", ", "]"))
    val buckets = OrderedCC.mkBuckets(order, binSizes)
    println(buckets.mkString("bins=[", ", ", "]"))
    val (graph = cg, longEdges = long) =
      ClusterGraph.stripLongEdges(ClusterGraph.fromBuckets(graph, buckets))
    val emb = ConGreedy(cg).mkPCEmbedding.copy(longEdges = long)
    os.write.over(
      os.pwd / s"${file.baseName}.svg",
      draw(emb, enumerateLabels(emb)).toString
    )
  end drawPearlChainFromFile

end PearlChainSamples
