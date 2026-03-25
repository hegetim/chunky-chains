package chunkychains.draw

import scalatags.Text.implicits.*, scalatags.Text.styles as css

import Styled.{cls, styles}

object PearlChainStyles:
  def defaultDark(graphSize: Int, config: PearlChainDrawing.Config) =
    styles(numberOfVertices = graphSize):
      cls("node-arc").forAllVertices(
        css.css("stroke") := "#ff7f00",
        css.css("stroke-width") := 4,
        css.css("fill") := "none"
      )
      cls("edge-arc").forAllShortEdges(
        css.css("stroke") := "#ffffff",
        css.css("stroke-width") := 1,
        css.css("fill") := "none"
      )
      cls("vertex-label").forAllVertexLabels(
        css.fontSize := config.labelFont.size,
        css.fontFamily := "sans-serif",
        css.css("fill") := "#ffffff"
      )
      cls("long-edge-label").forAllLongEdgeLabels(
        css.fontSize := config.labelFont.size * 0.85,
        css.fontFamily := "sans-serif",
        css.css("fill") := "#ffffff",
        css.textDecoration.underline
      )
      cls("long-edge-leader").forAllLongEdgeLeaders(
        css.css("stroke") := "#ffffff",
        css.css("stroke-width") := 1,
        css.css("fill") := "none"
      )
      cls("parent").forParentSvg(css.backgroundColor := "#222226")
end PearlChainStyles
