package chunkychains

import core.ClusterGraph
import layout.*
import draw.{PearlChainDrawing, PearlChainEmbedding, PearlChainStyles, SvgUtils}

import Main.*

object Main:
  def parseInput(file: os.Path) =
    val (graph, attrMap, eAttrs) = GraphIO.readGml(file.toIO)
    val vertexAttrs =
      val zero = core.SimpleGraph.Attrs()
      val res = Array.fill(graph.numberOfVertices)(zero)
      attrMap.foreach((v, a) => res(v) = a)
      res
    (graph = graph, vertexAttrs = vertexAttrs, edgeAttrs = eAttrs)
  end parseInput

  def draw(emb: PearlChainEmbedding, labels: IndexedSeq[String]) =
    PearlChainDrawing.withDefaults(emb, labels).mkSvg
end Main

@main def drawPearlChainFromFile(file: os.Path, c: Int) =
  val (graph, vAtt, eAtt) = Main.parseInput(file)
  val order = NodeCentroidHillClimbing(graph).run().order
  val (binSizes = binSizes) = OrderedCC(graph, c, order)
  val buckets = OrderedCC.mkBuckets(order, binSizes)
  val (graph = cg, longEdges = long) =
    ClusterGraph.stripLongEdges(ClusterGraph.fromBuckets(graph, buckets.wrap))
  val cgi = ImproveClusters(cg).run()
  val emb = ConGreedy(cgi).mkPCEmbedding.copy(longEdges = long)
  val svg = PearlChainDrawing
    .withDefaults(identity, PearlChainStyles.attrsLight(_, vAtt.wrap, eAtt))
    .apply(emb, vAtt.map(_.label).wrap)
    .mkSvg
  os.write.over(
    os.pwd / s"${file.baseName}.html",
    SvgUtils.wrapHtml(svg, file.baseName)
  )
end drawPearlChainFromFile

@main def drawPerfectChainFromFile(file: os.Path) =
  val (graph = graph, vertexAttrs = vertexAttrs) = Main.parseInput(file)
  val labels = vertexAttrs.map(_.label)
  val (c = c, clustering = clustering) = PerfectChain.binSearchMinC(graph)
  val (buckets = buckets) =
    OrderedCC.refineClustering(graph, clustering.wrap, c, 10)
  val (graph = cg, longEdges = long) =
    ClusterGraph.stripLongEdges(ClusterGraph.fromBuckets(graph, buckets.wrap))
  val cgi = ImproveClusters(cg).run()
  val emb = ConGreedy(cgi).mkPCEmbedding.copy(longEdges = long)
  os.write.over(
    os.pwd / s"${file.baseName}.html",
    SvgUtils.wrapHtml(draw(emb, labels.wrap), file.baseName)
  )
end drawPerfectChainFromFile
