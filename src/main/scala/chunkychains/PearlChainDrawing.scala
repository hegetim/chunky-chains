package chunkychains

import PearlChainDrawing.*
import SimpleGraph.{Edge, Vertex}
import CCEmbedding.{LR, EmbeddedVertex}
import Vec2D.fromPolar

import scalatags.DataConverters.*, scalatags.Text.all.*,
  scalatags.Text.svgTags.*, scalatags.Text.svgAttrs.*

import Math.{sin, tan, atan, PI => pi}
import collection.mutable

class PearlChainDrawing(config: PearlChainDrawing.Config)(emb: CCEmbedding):
  import config.{gateAngle => alpha, edgeGap => delta, *}, emb.numberOfClusters

  private val eps = 1e-8

  val radius =
    val s = sin(alpha / 2)
    var rmax = -1.0
    rmax = rmax max (emb.top.size * delta) / (2 * pi - alpha)
    for cid <- 1 until numberOfClusters - 1 do
      rmax = rmax max (emb.sizeOfTopGroup(cid) * 2 * delta) / s
        `max` (emb.sizeOfBottomGroup(cid) * 2 * delta) / s
        `max` (emb.group(cid, LR.Left).size * delta) / (pi - alpha)
        `max` (emb.group(cid, LR.Right).size * delta) / (pi - alpha)
    rmax max (emb.bottom.size * delta) / (2 * pi - alpha)
  end radius

  private val halfNodeGapAngle = nodeGap / (2 * radius)

  println(s"[DEBUG] half node gap angle is $halfNodeGapAngle")

  def nodeArc(fromPhi: Double, toPhi: Double, center: Vec2D) =
    println(s"[DEBUG] from φ=$fromPhi to φ=$toPhi center=$center")
    def from = fromPolar(radius, fromPhi + halfNodeGapAngle).flipY
    def to = fromPolar(radius, toPhi - halfNodeGapAngle).flipY
    def la = if (toPhi + 2 * pi - fromPhi) % (2 * pi) >= pi then "1" else "0"
    path(
      stroke := nodeStroke,
      strokeWidth := nodeStrokeWidth,
      fill := "none",
      d := s"M ${from + center} A $radius,$radius 0,$la,0 ${to + center}"
    )
  end nodeArc

  private def mkNodeArcs(cid: Int, side: LR, isTerminal: Boolean) =
    val cy = (2 * radius + clusterGap) * cid + radius
    val k = emb.group(cid, side).map(emb(_).neighbors.size).sum
    val l = if isTerminal then 2 * pi - alpha else pi - alpha
    var phi = side match
      case LR.Left  => (pi + alpha) / 2
      case LR.Right => 2 * pi - (pi - alpha) / 2
    for Vertex(_, nbrs) <- emb.group(cid, side).map(emb(_)) yield
      val start = phi
      phi = (phi + nbrs.size.toDouble / k * l) % (2 * pi)
      nodeArc(start, phi, Vec2D(0, cy))
  end mkNodeArcs

  def allNodeArcs =
    mkNodeArcs(cid = 0, side = LR.Right, isTerminal = true)
    ++ (1 to emb.numberOfClusters - 2).flatMap: cid =>
      mkNodeArcs(cid, side = LR.Left, isTerminal = false)
        ++ mkNodeArcs(cid, side = LR.Right, isTerminal = false)
    ++ mkNodeArcs(cid = numberOfClusters - 1, side = LR.Left, isTerminal = true)

  // EDGE ARC STUFF BELOW

  private def edgeArc(fromPhi: Double, toPhi: Double) =
    val from = fromPolar(radius, fromPhi).flipY
    val to = fromPolar(radius, toPhi).flipY
    val dp = toPhi - fromPhi
    if dp.abs - eps < pi && dp.abs + eps > pi then s"l ${to - from}"
    else
      val r1 = radius * tan((toPhi + 2 * pi - fromPhi) % (2 * pi))
      val cw = if dp < -pi || dp > 0 && dp < pi then "1" else "0"
      s"a $r1,$r1 0,0,$cw ${to - from}"
  end edgeArc

  def intraClusterEdge(fromPhi: Double, toPhi: Double, center: Vec2D) =
    val from = fromPolar(radius, fromPhi).flipY
    path(
      stroke := edgeStroke,
      strokeWidth := edgeStrokeWidth,
      fill := "none",
      d := s"M ${from + center} ${edgeArc(fromPhi, toPhi)}"
    )

  def interClusterEdge(
      fromPhi: Double,
      midPhi: Double,
      toPhi: Double,
      top: Vec2D
  ) =
    val from = fromPolar(radius, fromPhi).flipY
    val dy = 2 * radius + clusterGap - 2 * fromPolar(radius, midPhi).y.abs
    path(
      stroke := edgeStroke,
      strokeWidth := edgeStrokeWidth,
      fill := "none",
      d := s"M ${from + top} ${edgeArc(fromPhi, midPhi)} v $dy ${edgeArc(2 * pi - midPhi, toPhi)}"
    )
  end interClusterEdge

  // [REFACTOR] join with mkNodeArcs?
  private def mkFragments(
      updateEdgeArc: Edge => (PartialEdge => PartialEdge) => Unit,
      addNodeArc: NodeArc => Unit
  )(cid: Int, side: LR, isTerminal: Boolean) =
    val cy = (2 * radius + clusterGap) * cid + radius
    val k = emb.group(cid, side).map(emb(_).neighbors.size).sum
    val l = if isTerminal then 2 * pi - alpha else pi - alpha
    var phi = side match
      case LR.Left  => (pi + alpha) / 2
      case LR.Right => 2 * pi - (pi - alpha) / 2
    for Vertex(u, nbrs) <- emb.group(cid, side).map(emb(_)) yield
      val start = phi
      // todo make edge arcs...
      phi = (start + nbrs.size.toDouble / k * l) % (2 * pi)
      addNodeArc(NodeArc(start, phi, Vec2D(0, cy)))
      ???
  end mkFragments

  def allEdgeArcs =
    val buf = mutable.HashMap.empty[Edge, PartialEdge]

    for cid <- 0 until numberOfClusters do

      ???

  // cid: Int,
  // val c = Vec2D(0, (2 * radius + clusterGap) * cid + radius)

  def phiAtTopCluster(j: Int) =
    (((j + 0.5) / emb.top.size) * (2 * pi - alpha) + (pi - alpha) / 2 + pi + alpha) % (2 * pi)
  def phiAtBottomCluster(j: Int) =
    (((j + 0.5) / emb.bottom.size) * (2 * pi - alpha) + (pi - alpha) / 2 + alpha) % (2 * pi)

  def phiAtLeft(cid: Int, j: Int) =
    val k = emb.group(cid, LR.Left).size
    (((j + 0.5) / k) * (pi - alpha) + (pi - alpha) / 2 + alpha) % (2 * pi)
  def phiAtRight(cid: Int, j: Int) =
    val k = emb.group(cid, LR.Right).size
    (((j + 0.5) / k) * (pi - alpha) + (pi - alpha) / 2 + pi + alpha) % (2 * pi)

  private val gateHeight = radius * sin((pi - alpha) / 2)

  def phiAtTopOf(cid: Int, j: Int) =
    val k = emb.edgesToNextCluster(cid - 1).size
    (0.5 * pi) + atan((delta * (j + 0.5 - k / 2.0)) / gateHeight)
  def phiAtBottomOf(cid: Int, j: Int) =
    val k = emb.edgesToNextCluster(cid).size
    (1.5 * pi) + atan((delta * (j + 0.5 - k / 2.0)) / gateHeight)
end PearlChainDrawing

object PearlChainDrawing:
  private[PearlChainDrawing] case class PartialEdge(
      top: Vec2D,
      tpe: PartialEdgeType
  )

  private[PearlChainDrawing] enum PartialEdgeType:
    case HasStart(fromPhi: Double)
    case Intra(fromPhi: Double, toPhi: Double)
    case HasMid(fromPhi: Double, midPhi: Double)
    case Inter(fromPhi: Double, midPhi: Double, toPhi: Double)

  private[PearlChainDrawing] case class NodeArc(
      fromPhi: Double,
      toPhi: Double,
      center: Vec2D
  )

  case class Config(
      gateAngle: Double,
      edgeGap: Double,
      nodeGap: Double,
      clusterGap: Double,
      nodeStrokeWidth: Double,
      nodeStroke: String,
      edgeStrokeWidth: Double,
      edgeStroke: String
  )

  // def apply(cfg: NamedTuple.From[Config]) =
  //   new PearlChainDrawing(Config.apply.tupled(cfg.toTuple))(_)
end PearlChainDrawing
