package chunkychains.draw

import scalatags.Text.implicits.*, scalatags.Text.styles as css

import Styled.*
import chunkychains.core.SimpleGraph, SimpleGraph.{Edge, VertexAttrs}

object PearlChainStyles:
  def defaultDark(config: PearlChainDrawing.Config) =
    styles:
      forAllVertices:
        cls("node-arc")(
          css.css("stroke") := "#ff7f00",
          css.css("stroke-width") := 4,
          css.css("fill") := "none"
        )
      forAllShortEdges:
        cls("edge-arc")(
          css.css("stroke") := "#ffffff",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forAllVertexLabels:
        cls("vertex-label")(
          css.fontSize := config.labelFont.size,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#ffffff"
        )
      forAllLongEdgeLabels:
        cls("long-edge-label")(
          css.fontSize := config.labelFont.size * 0.85,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#ffffff",
          css.textDecoration.underline
        )
      forAllLongEdgeLeaders:
        cls("long-edge-leader")(
          css.css("stroke") := "#ffffff",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forTheParentSvg(cls("parent")(css.backgroundColor := "#222226"))

  def highlightPath(path: Seq[Int], config: PearlChainDrawing.Config) =
    val pathEdges = path
      .sliding(2)
      .map:
        case Seq(from, to) => Edge(from, to)
      .toSeq

    styles:
      forAllVertices:
        cls("node-arc")(
          css.css("stroke-width") := 4,
          css.css("fill") := "none"
        )
      forVerticesIn(path*):
        cls("node-arc-highlighted")(css.css("stroke") := "#ff7f00")
      (forVerticesNotIn(path*) & forShortEdgesNotIn(pathEdges*)
        & forAllLongEdgeLeaders):
        cls("flat")(css.css("stroke") := "#7f7f7f")
      forAllVertexLabels:
        cls("vertex-label")(
          css.fontSize := config.labelFont.size,
          css.fontFamily := "sans-serif"
        )
      (forVertexLabelsNotIn(path*) & forAllLongEdgeLabels):
        cls("text-flat")(css.css("fill") := "#7f7f7f")
      forVertexLabelsIn(path*):
        cls("text-highlighted")(css.css("fill") := "#ffffff")
      forAllShortEdges:
        cls("edge-arc")(
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forShortEdgesIn(pathEdges*):
        cls("edge-highlighted")(css.css("stroke") := "#ffffff")
      forAllLongEdgeLabels:
        cls("long-edge-label")(
          css.fontSize := config.labelFont.size * 0.85,
          css.fontFamily := "sans-serif",
          css.textDecoration.underline
        )
      forAllLongEdgeLeaders:
        cls("long-edge-leader")(
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forTheParentSvg(cls("parent")(css.backgroundColor := "#222226"))
  end highlightPath

  private def byAttr(attrs: IndexedSeq[VertexAttrs], f: VertexAttrs => String) =
    attrs.zipWithIndex
      .groupMap((va, _) => f(va))(_._2)
      .zipWithIndex
      .map:
        case ((key, vs), nr) => (key, (nr, vs))
      .toMap

  def attrsLight(
      config: PearlChainDrawing.Config,
      attrs: IndexedSeq[VertexAttrs]
  ) =
    val byNodeColor = byAttr(attrs, _.nodeColor)
    val byNodeLabelColor = byAttr(attrs, _.labelColor)
    styles:
      forAllVertices:
        cls("node-arc")(
          css.css("stroke-width") := 4,
          css.css("fill") := "none"
        )
      forAllVertexLabels:
        cls("vertex-label")(
          css.fontSize := config.labelFont.size,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#000000"
        )
      for (color, (id, vs)) <- byNodeColor do
        forVerticesIn(vs*):
          cls(s"node-arc-color-$id")(css.css("stroke") := color)
      for (labelColor, (id, vs)) <- byNodeLabelColor do
        forVertexLabelsIn(vs*):
          cls(s"vertex-label-color-$id")(css.css("fill") := labelColor)
      (forAllShortEdges & forAllLongEdgeLeaders):
        cls("edge-arc")(
          css.css("stroke") := "#000000",
          css.css("stroke-width") := 1,
          css.css("fill") := "none"
        )
      forAllLongEdgeLabels:
        cls("long-edge-label")(
          css.fontSize := config.labelFont.size * 0.85,
          css.fontFamily := "sans-serif",
          css.css("fill") := "#000000",
          css.textDecoration.underline
        )
      forTheParentSvg(cls("parent")(css.backgroundColor := "#ffffff"))
  end attrsLight
end PearlChainStyles
