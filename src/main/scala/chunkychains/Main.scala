package chunkychains

import core.ClusterGraph
import layout.*
import draw.{PearlChainDrawing, PearlChainEmbedding, PearlChainStyles, SvgUtils}

import Main.*

object Main:
  def parseInput(file: os.Path) = GraphIO.readGml(file)

  def draw(emb: PearlChainEmbedding, labels: IndexedSeq[String]) =
    PearlChainDrawing.withDefaults(emb, labels).mkSvg
end Main

@main def drawPearlChainFromFile(file: os.Path, c: Int) =
  val in = Main.parseInput(file)
  val order = NodeCentroidHillClimbing(in.simpleGraph).run().order
  val (binSizes = binSizes) = OrderedCC(in.simpleGraph, c, order)
  val buckets = OrderedCC.mkBuckets(order, binSizes)
  val (graph = cg, longEdges = long) = ClusterGraph.stripLongEdges:
    ClusterGraph.fromBuckets(in.simpleGraph, buckets.wrap)
  val cgi = ImproveClusters(cg).run()
  val emb = ConGreedy(cgi).mkPCEmbedding.copy(longEdges = long)
  val styles =
    PearlChainStyles.attrsLight(_, in.vertexAttributes, in.edgeAttributes)
  val svg =
    PearlChainDrawing.withDefaults(c => c, styles)(emb, in.vertexLabels).mkSvg
  os.write.over(
    os.pwd / s"${file.baseName}.html",
    SvgUtils.wrapHtml(svg, file.baseName)
  )
end drawPearlChainFromFile

@main def drawPerfectChainFromFile(file: os.Path) =
  val in = Main.parseInput(file)
  val (c = c, clustering = clustering) =
    PerfectChain.binSearchMinC(in.simpleGraph)
  val (buckets = buckets) =
    OrderedCC.refineClustering(in.simpleGraph, clustering.wrap, c, 0x99c0ffee)
  val (graph = cg, longEdges = long) = ClusterGraph.stripLongEdges:
    ClusterGraph.fromBuckets(in.simpleGraph, buckets.wrap)
  val cgi = ImproveClusters(cg).run()
  val emb = ConGreedy(cgi).mkPCEmbedding.copy(longEdges = long)
  os.write.over(
    os.pwd / s"${file.baseName}.html",
    SvgUtils.wrapHtml(draw(emb, in.vertexLabels), file.baseName)
  )
end drawPerfectChainFromFile
