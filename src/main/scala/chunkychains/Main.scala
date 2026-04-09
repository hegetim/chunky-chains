package chunkychains

import core.ClusterGraph
import layout.{ConGreedy, NodeCentroidHillClimbing, OrderedCC, PerfectChain}
import draw.{PearlChainDrawing, PearlChainEmbedding, PearlChainStyles, SvgUtils}

import Main.*

object Main:
  def parseInput(file: os.Path) =
    val (graph, attrMap) = GraphIO.readGml(file.toIO)
    val attrs =
      val zero = core.SimpleGraph.VertexAttrs()
      val res = Array.fill(graph.numberOfVertices)(zero)
      attrMap.foreach((v, a) => res(v) = a)
      res
    val labels = attrs.map(_.label)
    (graph = graph, labels = labels, attrs = attrs)
  end parseInput

  def draw(emb: PearlChainEmbedding, labels: IndexedSeq[String]) =
    PearlChainDrawing.withDefaults(emb, labels).mkSvg
end Main

@main def drawPearlChainFromFile(file: os.Path, c: Int) =
  val (graph, labels, attrs) = Main.parseInput(file)
  val order = NodeCentroidHillClimbing(graph).run().order
  val (binSizes = binSizes) = OrderedCC(graph, c, order)
  val buckets = OrderedCC.mkBuckets(order, binSizes)
  val (graph = cg, longEdges = long) =
    ClusterGraph.stripLongEdges(ClusterGraph.fromBuckets(graph, buckets.wrap))
  val emb = ConGreedy(cg).mkPCEmbedding.copy(longEdges = long)
  val svg = PearlChainDrawing
    .withDefaults(identity, PearlChainStyles.attrsLight(_, attrs.wrap))
    .apply(emb, labels.wrap)
    .mkSvg
  os.write.over(
    os.pwd / s"${file.baseName}.html",
    SvgUtils.wrapHtml(svg, file.baseName)
  )
end drawPearlChainFromFile

@main def drawPerfectChainFromFile(file: os.Path) =
  val (graph = graph, labels = labels) = Main.parseInput(file)
  val (c = c, clustering = clustering) = PerfectChain.binSearchMinC(graph)
  val (buckets = buckets) =
    OrderedCC.refineClustering(graph, clustering.wrap, c, 10)
  val (graph = cg, longEdges = long) =
    ClusterGraph.stripLongEdges(ClusterGraph.fromBuckets(graph, buckets.wrap))
  val emb = ConGreedy(cg).mkPCEmbedding.copy(longEdges = long)
  os.write.over(
    os.pwd / s"${file.baseName}.svg",
    draw(emb, labels.wrap).toString
  )
end drawPerfectChainFromFile

@main def drawBucketArrangement(file: os.Path, buckets: Int*) =
  val (graph = graph, labels = labels) = Main.parseInput(file)
  val (graph = cg, longEdges = long) = ClusterGraph.stripLongEdges:
    ClusterGraph.fromBuckets(graph, buckets.toIndexedSeq)
  val emb = ConGreedy(cg).mkPCEmbedding.copy(longEdges = long)
  os.write.over(
    os.pwd / s"${file.baseName}.svg",
    draw(emb, labels.wrap).toString
  )
end drawBucketArrangement
