# geometry.R
# Internal functions for computing arrow routing between rectangular nodes.
#
# The core problem: when you draw a segment between two node centers in
# ggplot2, the arrowhead gets buried under the destination box. You need the
# segment to start and end exactly at each box's border.
#
# The math: given a direction vector (ux, uy) from node 1 to node 2, the
# line exits a rectangle of half-width hw and half-height hh at a distance
# of min(hw / |ux|, hh / |uy|) from the center. We apply this to both nodes
# and return the trimmed start and end points.


#' Compute where a line segment exits two rectangular bounding boxes
#'
#' @description
#' Given two nodes defined by their centers and box half-dimensions, returns
#' the points where a straight line between them exits each node's bounding
#' box. Used internally by [dagbox_plot()] to route arrows cleanly to box
#' edges rather than running through nodes.
#'
#' @param x1,y1 Center of source node.
#' @param hw1,hh1 Half-width and half-height of source node's box.
#' @param x2,y2 Center of target node.
#' @param hw2,hh2 Half-width and half-height of target node's box.
#' @param pad Extra gap between box edge and arrow tip, in data units.
#'   Prevents the arrowhead from touching the box border. Default 0.07.
#'
#' @return Numeric vector of length 4: `c(x_start, y_start, x_end, y_end)`.
#'
#' @keywords internal
edge_endpoints <- function(x1, y1, hw1, hh1,
                            x2, y2, hw2, hh2,
                            pad = 0.07) {
  dx  <- x2 - x1
  dy  <- y2 - y1
  len <- sqrt(dx^2 + dy^2)

  # Degenerate case: nodes at the same position
  if (len < 1e-6) return(c(x1, y1, x2, y2))

  # Unit vector pointing from node 1 to node 2
  ux <- dx / len
  uy <- dy / len

  # How far along this direction until we hit node 1's box boundary?
  # For a rectangle, the boundary is reached at min(hw/|ux|, hh/|uy|).
  # We add `pad` to create a small gap outside the box.
  t1x <- if (abs(ux) > 1e-6) (hw1 + pad) / abs(ux) else Inf
  t1y <- if (abs(uy) > 1e-6) (hh1 + pad) / abs(uy) else Inf
  t1  <- min(t1x, t1y)

  # Same for node 2 (travel in the reverse direction from node 2's center)
  t2x <- if (abs(ux) > 1e-6) (hw2 + pad) / abs(ux) else Inf
  t2y <- if (abs(uy) > 1e-6) (hh2 + pad) / abs(uy) else Inf
  t2  <- min(t2x, t2y)

  c(x1 + ux * t1,   # arrow start x
    y1 + uy * t1,   # arrow start y
    x2 - ux * t2,   # arrow end x
    y2 - uy * t2)   # arrow end y
}


#' Compute routed coordinates for all edges in a DAG
#'
#' @description
#' Applies [edge_endpoints()] to every row of an edge data frame, looking up
#' each node's position and dimensions from the node data frame.
#'
#' @param nodes Node data frame (must already have defaults applied via
#'   [node_defaults()]).
#' @param edges Edge data frame (must already have defaults applied via
#'   [edge_defaults()]).
#' @param pad Passed to [edge_endpoints()].
#'
#' @return The `edges` data frame with four new columns added:
#'   `x`, `y` (arrow start) and `xend`, `yend` (arrow end).
#'
#' @keywords internal
compute_edge_coords <- function(nodes, edges, pad = 0.07) {

  # Build a fast lookup: node id -> row index
  node_idx <- setNames(seq_len(nrow(nodes)), nodes$id)

  coords <- lapply(seq_len(nrow(edges)), function(i) {
    e  <- edges[i, ]
    n1 <- nodes[node_idx[[e$from]], ]
    n2 <- nodes[node_idx[[e$to]],   ]

    edge_endpoints(
      n1$x, n1$y, n1$width / 2, n1$height / 2,
      n2$x, n2$y, n2$width / 2, n2$height / 2,
      pad = pad
    )
  })

  edges$x    <- vapply(coords, `[`, numeric(1), 1)
  edges$y    <- vapply(coords, `[`, numeric(1), 2)
  edges$xend <- vapply(coords, `[`, numeric(1), 3)
  edges$yend <- vapply(coords, `[`, numeric(1), 4)
  edges
}
