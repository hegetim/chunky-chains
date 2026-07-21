package chunkychains

import core.{ClusterGraph, SimpleGraph}
import layout.*
import draw.{PearlChainDrawing, PearlChainStyles, SvgUtils}
import chunkychains.optimize.{BucketIntegrity, Bucketwidth, Crossings, ORTools}

private val seed = 0x99c0ffee

object Algos:
  def arrangeHeur(simpleGraph: SimpleGraph, c: Int, mode: String) =
    val order = mode match
      case "bfs"   => OrderedCC.bfsOrder(simpleGraph)
      case "pca"   => OrderedCC.pcaOrder(simpleGraph)
      case "cmk"   => CuthillMcKee.bruteForceStart(simpleGraph).order
      case "nchc"  => NodeCentroidHillClimbing(simpleGraph).run().order
      case "bfs*"  => Adaptive.useBFS(simpleGraph, c, seed).ccOrder()
      case "pca*"  => Adaptive.usePCA(simpleGraph, c, seed).ccOrder()
      case "cmk*"  => Adaptive.useCMK(simpleGraph, c, seed).ccOrder()
      case "nchc*" => Adaptive.useNCHC(simpleGraph, c, seed).ccOrder()
      case "safe"  => Adaptive.safeStartNCHC(simpleGraph, c, seed).safeStart()
    val (binSizes = binSizes) = OrderedCC(simpleGraph, c, order)
    val buckets = OrderedCC.mkBuckets(order, binSizes)
    ClusterGraph.fromBuckets(simpleGraph, buckets.wrap)
  end arrangeHeur

  def embed(in: GraphIO.ProtoGraph, useCccm: Boolean) =
    in.simpleGraph.assertUndirected
    val c = in.graphAttributes.bucketCapacity
    val (buckets = buckets) = OrderedCC.refineClustering(in.clusterGraph, c, seed)
    val (graph = cg, longEdges = long) = ClusterGraph.stripLongEdges:
      ClusterGraph.fromBuckets(in.simpleGraph, buckets.wrap)
    // val (graph = cg, longEdges = long) = ClusterGraph.stripLongEdges(in.clusterGraph)
    val cgi = ImproveClusters(cg).run()
    (if useCccm then
       Crossings(cgi, ConfluentLayout.pseudoTracks(cgi), balance = true)
         .solveMilp()
         .emb
     else ConGreedy(cgi).mkPCEmbedding)
      .copy(longEdges = long)
  end embed
end Algos

@main def orderedBucketIntegrity(mode: String, path: os.Path, c: Int, out: os.Path) =
  val in = GraphIO.readGv(path)
  val cg = Algos.arrangeHeur(in.simpleGraph, c, mode)
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)
end orderedBucketIntegrity

@main def milpBucketIntegrity(path: os.Path, c: Int, out: os.Path, solver: Int) =
  val in = GraphIO.readGv(path)
  val cg = BucketIntegrity.milp(in.simpleGraph, c, ORTools.MilpSolver.fromOrdinal(solver)) getOrElse
    sys.error(s"Could not solve MILP for ${path.baseName}")
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)
end milpBucketIntegrity

@main def cpsatBucketIntegrity(path: os.Path, c: Int, out: os.Path) =
  val in = GraphIO.readGv(path)
  val cg = BucketIntegrity.cpsat(in.simpleGraph, c) // getOrElse
  // sys.error(s"Could not solve CPSAT for ${path.baseName}")
  // in.graphAttributes += "bucketCap" -> c.toString
  // val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  // os.write.over(out, dot)
end cpsatBucketIntegrity

@main def branchingBucketWidth(path: os.Path, out: os.Path) =
  val in = GraphIO.readGv(path)
  val (c = c, clustering = clustering) = PerfectChain.binSearchMinC(in.simpleGraph)
  val cg = ClusterGraph.fromBuckets(in.simpleGraph, clustering.wrap)
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)

@main def milpBucketWidth(path: os.Path, out: os.Path) =
  val in = GraphIO.readGv(path)
  val (c = c, cg = cg) = Bucketwidth.milp(in.simpleGraph).get
  in.graphAttributes += "bucketCap" -> c.toString
  val dot = GraphIO.writeGv(cg, in.vertexAttributes, in.edgeAttributes, in.graphAttributes)
  os.write.over(out, dot)

@main def drawPearlChainFromFile(file: os.Path, out: os.Path, safeGeo: Boolean) =
  val in = GraphIO.readGv(file)
  val emb = Algos.embed(in, useCccm = false)
  val styles = PearlChainStyles.attrsLight(_, in.vertexAttributes, in.edgeAttributes)
  val svg =
    PearlChainDrawing.withDefaults(_.copy(useSafeGeo = safeGeo), styles)(emb, in.vertexLabels).mkSvg
  os.write.over(out, s"<!doctype html>\n${SvgUtils.wrapHtml(svg, file.baseName)}")

@main def drawWithDefaultStyle(file: os.Path, out: os.Path, exactCccm: Boolean, safeGeo: Boolean) =
  val in = GraphIO.readGv(file)
  val emb = Algos.embed(in, useCccm = exactCccm)
  val svg = PearlChainDrawing
    .withDefaults(_.copy(useSafeGeo = safeGeo), PearlChainStyles.defaultLight)(emb, in.vertexLabels)
    .mkSvg
  os.write.over(out, s"<!doctype html>\n${SvgUtils.wrapHtml(svg, file.baseName)}")
end drawWithDefaultStyle
