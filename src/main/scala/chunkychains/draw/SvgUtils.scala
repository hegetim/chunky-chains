// SPDX-FileCopyrightText: 2026 Tim Hegemann <hegemann@informatik.uni-wuerzburg.de>
// SPDX-License-Identifier: AGPL-3.0-or-later

package chunkychains.draw

import scala.annotation.targetName
import scalatags.Text.svgTags.*, scalatags.Text.svgAttrs.{attr => _, tag => _, *},
  scalatags.stylesheet.*, scalatags.Text.styles as css,
  scalatags.Text.short.{attr => _, tag => _, *}, scalatags.Text.TypedTag

object SvgUtils:

  def wrapHtml(svg: TypedTag[String], title: String) =
    html(
      *.lang := "en",
      head(
        meta(*.charset := "UTF-8"),
        meta(
          *.name := "viewport",
          *.content := "width=device-width,initial-scale=1"
        ),
        tag("title")(title),
        script(
          raw:
            """const handleLongEdge = (ev) => {
              |  const target = ev.target.getAttribute('meta-target');
              |  document.getElementById(target).scrollIntoView();
              |};
              |const armLongEdgeLabels = () => {
              |  const longEdges = document.querySelectorAll(".long-edge-label");
              |  for (const lel of longEdges) {
              |    lel.onclick = (ev) => handleLongEdge(ev);
              |  }
              |  console.log(`document loaded.  ${longEdges.length} long edges augmented.`);
              |}
              |document.addEventListener("DOMContentLoaded", armLongEdgeLabels);""".stripMargin
        ),
        tag("style")(
          raw:
            """@media (orientation: landscape) {
            |  svg {
            |    width: 1280px;
            |  }
            |}
            |@media (orientation: portrait) {
            |  svg {
            |    width: 100vw;
            |  }
            |}""".stripMargin
        )
      ),
      body(
        css.margin := 0,
        svg
      )
    )

  // todo handle style's svg classes
  def mkSvg(frags: Seq[SvgFrag], padding: Vec2D, styles: Styled.Styles) =
    val (center = center, span = span) = SvgFrag.bbox(frags)
    val tl = center - span - padding
    val wh = 2 * (span + padding)
    svg(
      attr("xmlns") := "http://www.w3.org/2000/svg",
      viewBox := s"${tl.x} ${tl.y} ${wh.x} ${wh.y}",
      tag("style")(styles.styleSheetText),
      defs(
        marker(
          id := "arrow-extra",
          fill := "context-fill",
          stroke := "context-stroke",
          refX := 0,
          refY := 4,
          markerWidth := 10,
          markerHeight := 8,
          viewBox := "0 0 10 8",
          orient := "auto-start-reverse",
          markerUnits := "userSpaceOnUse",
          path(
            strokeLinejoin := "round",
            d := "M 8.5 4 H 1.5 M 6 4 L 4 1 L 9 4 L 4 7 z"
          )
        ),
        marker(
          id := "arrow-inline",
          fill := "context-stroke",
          stroke := "context-stroke",
          refX := 5,
          refY := 0,
          markerWidth := 6,
          markerHeight := 9,
          viewBox := "0 -4.5 6 9",
          orient := "auto-start-reverse",
          markerUnits := "userSpaceOnUse",
          path(
            strokeLinejoin := "round",
            d := "M 5 0 Q 1.5,-1 0.5,-4 1.5,-1 5.5,0 1.5,1 0.5,4 1.5,1 5,0 z"
          )
        )
      ),
      styles.svgClasses,
      frags.map(_.frag)
    )
  end mkSvg

  case class FontSettings(
      size: Double,
      lineHeight: Double,
      baselineRatio: Double,
      letterAspectRatio: Double
  )

  object FontSettings:
    val defaults = FontSettings(
      size = 11,
      lineHeight = 1.2,
      baselineRatio = 0.15,
      letterAspectRatio = 0.61
    )
end SvgUtils

case class SvgFrag(frag: TypedTag[String], bbCenter: Vec2D, bbSpan: Vec2D)

object SvgFrag:
  def apply(frag: TypedTag[String])(pts: Vec2D*): SvgFrag =
    val (center = bbCenter, span = bbSpan) = bbox(pts)
    SvgFrag(frag, bbCenter, bbSpan)

  @targetName("bboxOfPts") def bbox(
      pts: Seq[Vec2D]
  ): (center: Vec2D, span: Vec2D) =
    val (xmin, xmax) = pts.map(_.x).min -> pts.map(_.x).max
    val (ymin, ymax) = pts.map(_.y).min -> pts.map(_.y).max
    val span = 0.5 * Vec2D(xmax - xmin, ymax - ymin)
    (center = Vec2D(xmin + span.x, ymin + span.y), span = span)

  @targetName("bboxOfFrags") def bbox(
      frags: Seq[SvgFrag]
  ): (center: Vec2D, span: Vec2D) =
    bbox:
      frags.flatMap: f =>
        Seq(
          f.bbCenter - f.bbSpan,
          f.bbCenter - f.bbSpan.flipY,
          f.bbCenter + f.bbSpan,
          f.bbCenter + f.bbSpan.flipY
        )
end SvgFrag

class BiLinearStyles(config: BiLinearDrawing.Config) extends StyleSheet:
  initStyleSheet()

  override def customSheetName: Option[String] = Some("bilinear")

  val `edge-arc` = cls(
    css.css("stroke") := config.edgeStroke,
    css.css("stroke-width") := config.edgeStrokeWidth,
    css.css("fill") := "none"
  )

  val `node-marker` = cls(
    css.css("stroke") := config.nodeStroke,
    css.css("stroke-width") := config.nodeStrokeWidth,
    css.css("fill") := config.nodeFill
  )

  val `vertex-label` = cls(
    css.fontSize := config.labelFontSize,
    css.fontFamily := "sans-serif",
    css.css("fill") := config.labelColor
  )
end BiLinearStyles
