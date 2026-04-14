# plot.R
# Main user-facing function.


#' Draw a rectangular-node DAG in ggplot2
#'
#' @description
#' The main dagbox function. Supply a node table and an edge table; dagbox
#' routes the arrows to box boundaries and returns a ggplot object.
#'
#' The key thing dagbox handles for you: ggplot2 has no native way to stop an
#' arrow at the edge of a rectangle. Without routing, arrowheads get buried
#' under the destination box. [dagbox_plot()] computes the correct start and
#' end points for every arrow using the geometry in [edge_endpoints()].
#'
#' The returned object is a standard ggplot, so you can keep adding to it
#' with `+` — for example, `+ labs(title = "My DAG")` or
#' `+ annotate("text", ...)` to add custom labels.
#'
#' @param nodes A data frame describing the nodes (boxes). Required columns:
#' \describe{
#'   \item{`id`}{Unique character identifier. Used to reference nodes in
#'     `edges`.}
#'   \item{`label`}{Display text shown inside the box. Use `"\n"` for line
#'     breaks.}
#'   \item{`x`}{Horizontal center position (data coordinates).}
#'   \item{`y`}{Vertical center position (data coordinates).}
#' }
#' Optional columns (defaults applied if absent):
#' \describe{
#'   \item{`width`}{Box width. Default `1.5`.}
#'   \item{`height`}{Box height. Default `0.70`.}
#'   \item{`latent`}{Logical. If `TRUE`, the node gets a dashed red border
#'     (the standard DAG convention for unobserved/latent variables).
#'     Default `FALSE`.}
#'   \item{`color`}{Border color. Default `"black"`, or `"#E41A1C"` (red)
#'     if `latent = TRUE`.}
#'   \item{`fill`}{Box fill color. Default `"white"`.}
#'   \item{`text_color`}{Label color. Defaults to `color`.}
#'   \item{`fontface`}{`"plain"`, `"bold"`, or `"italic"`. Default
#'     `"plain"`.}
#'   \item{`text_size`}{Label size in ggplot2 units. Default `3.0`.}
#'   \item{`border_lwd`}{Border line width. Default `0.7`. Set higher (e.g.
#'     `1.4`) to visually emphasize a node such as a collider.}
#' }
#'
#' @param edges A data frame describing the directed edges (arrows). Required
#'   columns:
#' \describe{
#'   \item{`from`}{`id` of the source node (arrow tail).}
#'   \item{`to`}{`id` of the target node (arrow head).}
#' }
#' Optional columns:
#' \describe{
#'   \item{`color`}{Arrow color. Default `"black"`.}
#'   \item{`linewidth`}{Arrow line width. Default `1.0`.}
#'   \item{`linetype`}{`"solid"` or `"dashed"`. Default `"solid"`.}
#' }
#'
#' @param xlim,ylim Numeric vectors of length 2 for plot axis limits. If
#'   `NULL` (default), limits are computed automatically from node positions
#'   with padding.
#' @param pad Numeric. Gap between each node's border and the arrow tip, in
#'   data units. Prevents arrowheads from touching the box. Default `0.07`.
#' @param arrow_size Arrowhead length in cm. Default `0.20`.
#' @param theme A ggplot2 theme object. Default [dagbox_theme()].
#'
#' @return A `ggplot` object.
#' @export
#'
#' @examples
#' # Simple confounder DAG
#' nodes <- data.frame(
#'   id     = c("X",           "Y",          "U"),
#'   label  = c("Treatment\n(X)", "Outcome\n(Y)", "Confounder\n(U)"),
#'   x      = c(1,             4,            2.5),
#'   y      = c(1.5,           1.5,          3),
#'   latent = c(FALSE,         FALSE,        TRUE)
#' )
#'
#' edges <- data.frame(
#'   from  = c("X", "U",    "U"),
#'   to    = c("Y", "X",    "Y"),
#'   color = c("black", "red", "red")
#' )
#'
#' dagbox_plot(nodes, edges) +
#'   ggplot2::labs(title = "Simple Confounding DAG")
dagbox_plot <- function(nodes, edges,
                         xlim       = NULL,
                         ylim       = NULL,
                         pad        = 0.07,
                         arrow_size = 0.20,
                         theme      = dagbox_theme()) {

  # --- Apply defaults --------------------------------------------------------
  nodes <- node_defaults(nodes)
  edges <- edge_defaults(edges)

  # --- Validate edge ids exist in nodes -------------------------------------
  bad_from <- setdiff(edges$from, nodes$id)
  bad_to   <- setdiff(edges$to,   nodes$id)
  if (length(bad_from) > 0)
    stop("edges$from contains ids not found in nodes$id: ",
         paste(bad_from, collapse = ", "), call. = FALSE)
  if (length(bad_to) > 0)
    stop("edges$to contains ids not found in nodes$id: ",
         paste(bad_to, collapse = ", "), call. = FALSE)

  # --- Compute routed arrow coordinates -------------------------------------
  edges <- compute_edge_coords(nodes, edges, pad = pad)

  # --- Auto-compute plot limits if not supplied -----------------------------
  half_w <- max(nodes$width)  / 2
  half_h <- max(nodes$height) / 2
  if (is.null(xlim)) xlim <- c(min(nodes$x) - half_w * 1.5,
                                max(nodes$x) + half_w * 1.5)
  if (is.null(ylim)) ylim <- c(min(nodes$y) - half_h * 2.0,
                                max(nodes$y) + half_h * 2.0)

  # --- Build plot -----------------------------------------------------------
  p <- ggplot2::ggplot() +
    ggplot2::coord_fixed(ratio = 1, xlim = xlim, ylim = ylim) +
    theme

  # Draw edges first so node boxes render on top and cover the line ends
  for (i in seq_len(nrow(edges))) {
    e <- edges[i, ]
    p <- p + ggplot2::annotate(
      "segment",
      x         = e$x,
      y         = e$y,
      xend      = e$xend,
      yend      = e$yend,
      arrow     = ggplot2::arrow(length = ggplot2::unit(arrow_size, "cm"),
                                  type = "closed"),
      linewidth = e$linewidth,
      color     = e$color,
      linetype  = e$linetype
    )
  }

  # Draw nodes (box then label) on top of edges
  for (i in seq_len(nrow(nodes))) {
    nd <- nodes[i, ]
    p <- p +
      ggplot2::annotate(
        "rect",
        xmin      = nd$x - nd$width  / 2,
        xmax      = nd$x + nd$width  / 2,
        ymin      = nd$y - nd$height / 2,
        ymax      = nd$y + nd$height / 2,
        fill      = nd$fill,
        color     = nd$color,
        linewidth = nd$border_lwd,
        linetype  = nd$linetype
      ) +
      ggplot2::annotate(
        "text",
        x          = nd$x,
        y          = nd$y,
        label      = nd$label,
        size       = nd$text_size,
        fontface   = nd$fontface,
        color      = nd$text_color,
        lineheight = 0.9
      )
  }

  p
}
