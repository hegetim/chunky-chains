package chunkychains

import core.ClusterGraph
import layout.{ConGreedy, NodeCentroidHillClimbing, OrderedCC, PerfectChain}
import draw.{PearlChainDrawing, PearlChainEmbedding}

import Main.*

object Main:
  def parseInput(file: os.Path) =
    val (graph, attrs) = GraphIO.readGml(file.toIO)
    val labels =
      val res = Array.fill(graph.numberOfVertices)("")
      attrs.foreach((v, attr) => res(v) = attr.label)
      res
    (graph = graph, labels = labels)

  def draw(emb: PearlChainEmbedding, labels: IndexedSeq[String]) =
    PearlChainDrawing.withDefaults(emb, labels).mkSvg
end Main

@main def drawPearlChainFromFile(file: os.Path, c: Int) =
  val (graph, labels) = Main.parseInput(file)
  val order = NodeCentroidHillClimbing(graph).run().order
  val (binSizes = binSizes) = OrderedCC(graph, c, order)
  val buckets = OrderedCC.mkBuckets(order, binSizes)
  val (graph = cg, longEdges = long) =
    ClusterGraph.stripLongEdges(ClusterGraph.fromBuckets(graph, buckets.wrap))
  val emb = ConGreedy(cg).mkPCEmbedding.copy(longEdges = long)
  os.write.over(
    os.pwd / s"${file.baseName}.svg",
    draw(emb, labels.wrap).toString
  )
end drawPearlChainFromFile

@main def drawPerfectChainFromFile(file: os.Path) =
  val (graph, labels) = Main.parseInput(file)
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
  val (graph, labels) = Main.parseInput(file)
  val (graph = cg, longEdges = long) = ClusterGraph.stripLongEdges:
    ClusterGraph.fromBuckets(graph, buckets.toIndexedSeq)
  val emb = ConGreedy(cg).mkPCEmbedding.copy(longEdges = long)
  os.write.over(
    os.pwd / s"${file.baseName}.svg",
    draw(emb, labels.wrap).toString
  )
end drawBucketArrangement
