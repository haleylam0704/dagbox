# theme.R
# ggplot2 theme for DAG figures.


#' Clean ggplot2 theme for DAG figures
#'
#' @description
#' A minimal theme that removes axes, gridlines, and tick marks — the
#' standard look for a causal diagram. Based on [ggplot2::theme_minimal()].
#' Applied by default in [dagbox_plot()], but can be replaced with any
#' ggplot2 theme.
#'
#' @param base_size Base font size in points. Default 11.
#'
#' @return A ggplot2 theme object.
#' @export
#'
#' @examples
#' library(ggplot2)
#'
#' # Use as a standalone theme
#' ggplot() + dagbox_theme()
#'
#' # Or pass to dagbox_plot()
#' nodes <- data.frame(id="X", label="X", x=0, y=0)
#' edges <- data.frame(from=character(0), to=character(0))
#' dagbox_plot(nodes, edges, theme = dagbox_theme(base_size = 14))
dagbox_theme <- function(base_size = 11) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      panel.grid    = ggplot2::element_blank(),
      axis.text     = ggplot2::element_blank(),
      axis.title    = ggplot2::element_blank(),
      axis.ticks    = ggplot2::element_blank(),
      plot.title    = ggplot2::element_text(face = "bold"),
      plot.subtitle = ggplot2::element_text(color = "gray35",
                                             lineheight = 1.2)
    )
}
