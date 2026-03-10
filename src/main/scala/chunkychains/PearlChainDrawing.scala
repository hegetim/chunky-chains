package chunkychains

import PearlChainDrawing.*
import SimpleGraph.{Edge, Vertex}
import CCEmbedding.{LR, EmbeddedVertex}
import Vec2D.fromPolar

import scalatags.DataConverters.*, scalatags.Text.all.*,
  scalatags.Text.svgTags.*, scalatags.Text.svgAttrs.*

import Math.{sin, cos, tan, atan, sqrt, PI => pi}
import collection.mutable

class PearlChainDrawing(config: PearlChainDrawing.Config)(emb: CCEmbedding):
  import config.{gateAngle => alpha, edgeGap => delta, *}, emb.numberOfClusters

  private val eps = 1e-8

  // todo check if these are still correct for gate nodes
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

  private def nodeArc(fromPhi: Double, toPhi: Double, center: Vec2D) =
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

  private def edgeArc(fromPhi: Double, toPhi: Double) =
    val from = fromPolar(radius, fromPhi).flipY
    val to = fromPolar(radius, toPhi).flipY
    val dp = toPhi - fromPhi
    if dp.abs - eps < pi && dp.abs + eps > pi then s"l ${to - from}"
    else
      val r1 = radius * tan((dp + 2 * pi) % (2 * pi) / 2)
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

  def mkFragments =
    import PartialEdgeType.*

    val nodeArcs = mutable.ArrayBuffer.empty[NodeArc]
    val edgeArcs = mutable.HashMap.empty[Edge, PartialEdge]

    def handleGroup(cid: Int, side: LR, isTerminal: Boolean) =
      val center = Vec2D(0, (2 * radius + clusterGap) * cid + radius)
      val groupSize = emb.group(cid, side).map(emb(_).neighbors.size).sum
      val groupSpan = if isTerminal then 2 * pi - alpha else pi - alpha
      val edgeSpan = groupSpan / groupSize
      var phi = side match
        case LR.Left  => (pi + alpha) / 2
        case LR.Right => 2 * pi - (pi - alpha) / 2
      for Vertex(u, nbrs) <- emb.group(cid, side).map(emb(_)) do
        val start = phi
        println:
          s"handling vertex $u with edges ${emb.edgesAtVertexOrdered(u).mkString(", ")}"
        phi = (phi + edgeSpan / 2) % (2 * pi)
        for edge <- emb.edgesAtVertexOrdered(u) do
          edgeArcs.updateWith(edge.undirected): maybePartialEdge =>
            maybePartialEdge match
              case None => Some(PartialEdge(center, HasStart(phi)))
              case Some(PartialEdge(t, HasStart(fromPhi))) =>
                Some(PartialEdge(t, Intra(fromPhi, phi)))
              case Some(PartialEdge(t, HasMid(fromPhi, midPhi))) =>
                Some(PartialEdge(t, Inter(fromPhi, midPhi, phi)))
              case Some(PartialEdge(t, _: Intra | _: Inter)) =>
                sys.error(s"$maybePartialEdge is already complete")
          phi = (phi + edgeSpan) % (2 * pi)
        end for

        phi = (start + nbrs.size.toDouble / groupSize * groupSpan) % (2 * pi)
        nodeArcs += NodeArc(start, phi, center)
      end for
    end handleGroup

    val gateHeight = radius * cos(alpha / 2)
    val gateWidth = 2 * sqrt(radius * radius - gateHeight * gateHeight)

    def handleGate(cid: Int) =
      val edges = emb.edgesToNextOrdered(cid)
      val k = edges.size + 1
      val edgeDist = gateWidth / k
      for (edge, j) <- edges.zipWithIndex do
        val phi = 1.5 * pi + atan((j + 1 - k / 2.0) * edgeDist / gateHeight)
        edgeArcs.updateWith(edge.undirected): maybePartialEdge =>
          maybePartialEdge match
            case Some(PartialEdge(top, HasStart(fromPhi))) =>
              Some(PartialEdge(top, HasMid(fromPhi, phi)))
            case _ =>
              sys.error:
                s"inter cluster edge $edge should be mid (but was $maybePartialEdge)"
      end for
    end handleGate

    handleGroup(cid = 0, side = LR.Right, isTerminal = true)
    handleGate(cid = 0)
    for cid <- 1 to numberOfClusters - 2 do
      handleGroup(cid, side = LR.Right, isTerminal = false)
      handleGroup(cid, side = LR.Left, isTerminal = false)
      handleGate(cid)
    handleGroup(cid = numberOfClusters - 1, side = LR.Left, isTerminal = true)

    edgeArcs.values.toSeq.map:
      case PartialEdge(center, Intra(fromPhi, toPhi)) =>
        intraClusterEdge(fromPhi, toPhi, center)
      case PartialEdge(top, Inter(fromPhi, midPhi, toPhi)) =>
        interClusterEdge(fromPhi, midPhi, toPhi, top)
      case err => sys.error(s"incomplete edge: $err")
    ++ nodeArcs.map:
      case NodeArc(fromPhi, toPhi, center) => nodeArc(fromPhi, toPhi, center)
  end mkFragments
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
end PearlChainDrawing
