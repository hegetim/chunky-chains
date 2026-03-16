package chunkychains

import PearlChainDrawing.{LabelType => LT, *}
import SimpleGraph.{Edge, Vertex}
import CCEmbedding.{LR, EmbeddedVertex}
import Vec2D.fromPolar

import scalatags.Text.implicits.*, scalatags.Text.svgTags.*,
  scalatags.Text.svgAttrs.*

import Math.{sin, cos, tan, atan, sqrt, signum, PI => pi}
import collection.mutable

class PearlChainDrawing(config: PearlChainDrawing.Config)(
    emb: CCEmbedding,
    vertexLabels: IndexedSeq[String]
):
  import config.{gateAngle => alpha, *}, emb.numberOfClusters

  private val eps = 1e-8

  val radius =
    val s = 2 * sin(alpha / 2)
    var rmax = (emb.top.size * edgeGap) / (2 * pi - alpha)
    rmax = rmax max ((emb.sizeOfBottomGroup(clusterId = 0) + 1) * edgeGap) / s
    for cid <- 1 until numberOfClusters - 1 do
      rmax = ((emb.sizeOfBottomGroup(cid) + 1) * edgeGap) / s
        `max` ((emb.group(cid, LR.Left).size + 1) * edgeGap) / (pi - alpha)
        `max` ((emb.group(cid, LR.Right).size + 1) * edgeGap) / (pi - alpha)
    rmax max (emb.bottom.size * edgeGap) / (2 * pi - alpha)
  end radius
  private val r2 = radius * radius

  private val halfNodeGapAngle = nodeGap / (2 * radius)

  private def nodeArc(fromPhi: Double, toPhi: Double, center: Vec2D) =
    def from = fromPolar(radius, fromPhi + halfNodeGapAngle).flipY
    def to = fromPolar(radius, toPhi - halfNodeGapAngle).flipY
    def la = if (toPhi + 2 * pi - fromPhi) % (2 * pi) >= pi then "1" else "0"
    SvgFrag(
      frag = path(
        stroke := nodeStroke,
        strokeWidth := nodeStrokeWidth,
        fill := "none",
        d := s"M ${from + center} A $radius,$radius 0,$la,0 ${to + center}"
      ),
      bbCenter = center,
      bbSpan = Vec2D(radius, radius)
    )
  end nodeArc

  def intraClusterEdge(fromPhi: Double, toPhi: Double, center: Vec2D) =
    val from = fromPolar(radius, fromPhi).flipY
    val to = fromPolar(radius, toPhi).flipY
    val dp = toPhi - fromPhi
    val chord =
      if dp.abs - eps < pi && dp.abs + eps > pi then s"l ${to - from}"
      else
        val r1 = radius * tan((dp + 2 * pi) % (2 * pi) / 2)
        val cw = if dp < -pi || dp > 0 && dp < pi then "1" else "0"
        s"a $r1,$r1 0,0,$cw ${to - from}"
    SvgFrag(
      frag = path(
        stroke := edgeStroke,
        strokeWidth := edgeStrokeWidth,
        fill := "none",
        d := s"M ${from + center} $chord"
      ),
      bbCenter = center,
      bbSpan = Vec2D(radius, radius)
    )
  end intraClusterEdge

  private def pseudoArc(fromPhi: Double, toPhi: Double, outgoing: Boolean) =
    val from = fromPolar(radius, fromPhi).flipY
    val to = fromPolar(radius, toPhi).flipY
    val psi =
      (toPhi - fromPhi + 2 * pi) % (2 * pi) min (fromPhi - toPhi + 2 * pi) % (2 * pi)
    val r1 = radius * tan(psi / 2)
    val l = 4 * r1 / 3 * tan((pi - psi) / 4)
    if outgoing then
      s"c ${-from.unit * l} ${to - from - Vec2D(0, l)} ${to - from}"
    else s"c ${Vec2D(0, l)} ${to - from - (to.unit * l)} ${to - from}"
  end pseudoArc

  def interClusterEdge(
      fromPhi: Double,
      midPhi: Double,
      toPhi: Double,
      top: Vec2D
  ) =
    val from = fromPolar(radius, fromPhi).flipY
    val dy = 2 * radius + clusterGap - 2 * fromPolar(radius, midPhi).y.abs
    val pt1 = pseudoArc(fromPhi, midPhi, outgoing = true)
    val pt2 = pseudoArc(2 * pi - midPhi, toPhi, outgoing = false)
    SvgFrag(
      frag = path(
        stroke := edgeStroke,
        strokeWidth := edgeStrokeWidth,
        fill := "none",
        d := s"M ${from + top} $pt1 v $dy $pt2"
      ),
      bbCenter = top + Vec2D(0, radius + 0.5 * dy),
      bbSpan = Vec2D(radius, 2 * radius)
    )
  end interClusterEdge

  private val baselineOffset = labelFontSize * (baselineRatio - 0.5)
  def labels(allTargets: Seq[LabelTarget]) =
    def placeLabel(side: LR, y: Double) =
      val yy = y + labelFontSize / 2 * -signum(y)
      val xx = sqrt(r2 - yy * yy) + labelDisplacement
      side match
        case LR.Left  => Vec2D(-xx, y - baselineOffset)
        case LR.Right => Vec2D(xx, y - baselineOffset)

    val res = mutable.ArrayBuffer.empty[SvgFrag]
    for ((c, side), targets) <- allTargets.groupBy(t => (t.center, t.side)) do
      val (groupSorted, yTargets) = targets
        .map(t => t -> fromPolar(radius, t.phi).flipY.y * labelExcentricity)
        .sortBy(_._2)
        .unzip
      val ys = MatchLabels
        .leastSquares(labelCandidates, yTargets)
        .map(labelCandidates(_))
      for (LabelTarget(_, s, _, tpe), yy) <- groupSorted zip ys do
        val pos = c + placeLabel(side, yy)
        res += SvgFrag(
          frag = text(
            x := pos.x,
            y := pos.y,
            textAnchor := (side match
              case LR.Left  => "end"
              case LR.Right => "start"),
            fontSize := labelFontSize,
            fill := labelStroke,
            s
          ),
          bbCenter = pos,
          bbSpan = Vec2D(s.length * letterAspectRatio, 1) * labelFontSize
        )
      end for
    end for
    res
  end labels

  def mkFragments =
    import PartialEdgeType.*

    val nodeArcs = mutable.ArrayBuffer.empty[NodeArc]
    val edgeArcs = mutable.HashMap.empty[Edge, PartialEdge]
    val labelTargets = mutable.ArrayBuffer.empty[LabelTarget]

    def handleGroup(cid: Int, side: LR, isTerminal: Boolean) =
      val center = Vec2D(0, (2 * radius + clusterGap) * cid + radius)
      val group = emb.group(cid, side)
      val groupSize = group.map(emb(_).neighbors.size).sum + group.size
      val groupSpan = if isTerminal then 2 * pi - alpha else pi - alpha
      val edgeSpan = groupSpan / groupSize
      var phi = side match
        case LR.Left  => (pi + alpha) / 2
        case LR.Right => 2 * pi - (pi - alpha) / 2
      for Vertex(u, nbrs) <- group.map(emb(_)) do
        val start = phi
        phi = (phi + edgeSpan) % (2 * pi)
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

        phi = (start + (nbrs.size + 1) / 2.0 * edgeSpan) % (2 * pi)
        labelTargets += LabelTarget(phi, vertexLabels(u), center, LT.Vertex)

        phi = (start + (nbrs.size + 1) * edgeSpan) % (2 * pi)
        nodeArcs += NodeArc(start, phi, center)
      end for
    end handleGroup

    val gateHeight = radius * cos(alpha / 2)
    val gateWidth = 2 * sqrt(r2 - gateHeight * gateHeight)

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
    ++ labels(labelTargets.toSeq)
  end mkFragments

  val labelCandidates =
    val d = lineHeight * labelFontSize
    val res = mutable.ArrayBuffer(0.0)
    var y = d
    while y < radius do
      res += y
      res += -y
      y += d
    res.sortInPlace().toIndexedSeq

  // def viewBox =
  //   val margin = 0.1 * radius
  //   val left = -radius - margin // todo handle labels :(
  //   val top = -margin
  //   val width = 2 * (radius + margin) // todo handle labels :(
  //   val height =
  //     2 * (margin + radius) + (numberOfClusters - 1) * (2 * radius + clusterGap)
  //   s"$left $top $width $height"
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

  private[PearlChainDrawing] case class LabelTarget(
      phi: Double,
      text: String,
      center: Vec2D,
      tpe: LabelType
  ):
    val side = if phi >= pi / 2 && phi <= 3 * pi / 2 then LR.Left else LR.Right

  private[PearlChainDrawing] enum LabelType { case Vertex, LongEdge }

  case class Config(
      gateAngle: Double,
      edgeGap: Double,
      nodeGap: Double,
      clusterGap: Double,
      nodeStrokeWidth: Double,
      nodeStroke: String,
      edgeStrokeWidth: Double,
      edgeStroke: String,
      labelFontSize: Double,
      lineHeight: Double,
      baselineRatio: Double,
      letterAspectRatio: Double,
      labelStroke: String,
      labelDisplacement: Double,
      labelExcentricity: Double
  )

  object withDefaults:
    private val cfg = PearlChainDrawing.Config(
      gateAngle = Math.PI / 3,
      edgeGap = 10,
      nodeGap = 4,
      clusterGap = 20,
      nodeStrokeWidth = 4,
      nodeStroke = "#ff7f00",
      edgeStrokeWidth = 1,
      edgeStroke = "#cccccc",
      labelFontSize = 11,
      labelStroke = "#cccccc",
      lineHeight = 1.2,
      baselineRatio = 0.15,
      letterAspectRatio = 0.61,
      labelDisplacement = 3,
      labelExcentricity = 1.05
    )

    def apply(
        emb: CCEmbedding,
        vertexLabels: IndexedSeq[String]
    ): PearlChainDrawing = PearlChainDrawing(cfg)(emb, vertexLabels)
    def apply(
        f: Config => Config
    )(emb: CCEmbedding, vertexLabels: IndexedSeq[String]): PearlChainDrawing =
      PearlChainDrawing(f(cfg))(emb, vertexLabels)
  end withDefaults
end PearlChainDrawing
