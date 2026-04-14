# defaults.R
# Functions that fill in optional columns with sensible defaults, so users
# only have to specify what they actually want to change.


#' Apply default values to a node data frame
#'
#' @description
#' Fills in optional styling columns if they are absent from the node data
#' frame. Called automatically by [dagbox_plot()]; users do not need to call
#' this directly.
#'
#' @param nodes A data frame with required columns `id`, `label`, `x`, `y`.
#'
#' @return The node data frame with all optional columns present.
#'
#' @keywords internal
node_defaults <- function(nodes) {

  required <- c("id", "label", "x", "y")
  missing  <- setdiff(required, names(nodes))
  if (length(missing) > 0) {
    stop("nodes is missing required columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }

  # Geometry defaults
  if (!"width"      %in% names(nodes)) nodes$width      <- 1.5
  if (!"height"     %in% names(nodes)) nodes$height     <- 0.70

  # Latent (unobserved) nodes get a dashed red border by convention
  if (!"latent"     %in% names(nodes)) nodes$latent     <- FALSE
  if (!"color"      %in% names(nodes)) {
    nodes$color <- ifelse(nodes$latent, "#E41A1C", "black")
  }
  if (!"linetype"   %in% names(nodes)) {
    nodes$linetype <- ifelse(nodes$latent, "dashed", "solid")
  }

  # Text and fill defaults
  if (!"fill"       %in% names(nodes)) nodes$fill       <- "white"
  if (!"text_color" %in% names(nodes)) nodes$text_color <- nodes$color
  if (!"fontface"   %in% names(nodes)) nodes$fontface   <- "plain"
  if (!"text_size"  %in% names(nodes)) nodes$text_size  <- 3.0
  if (!"border_lwd" %in% names(nodes)) nodes$border_lwd <- 0.7

  nodes
}


#' Apply default values to an edge data frame
#'
#' @description
#' Fills in optional styling columns if they are absent from the edge data
#' frame. Called automatically by [dagbox_plot()].
#'
#' @param edges A data frame with required columns `from` and `to`.
#'
#' @return The edge data frame with all optional columns present.
#'
#' @keywords internal
edge_defaults <- function(edges) {

  required <- c("from", "to")
  missing  <- setdiff(required, names(edges))
  if (length(missing) > 0) {
    stop("edges is missing required columns: ", paste(missing, collapse = ", "),
         call. = FALSE)
  }

  if (!"color"     %in% names(edges)) edges$color     <- "black"
  if (!"linewidth" %in% names(edges)) edges$linewidth  <- 1.0
  if (!"linetype"  %in% names(edges)) edges$linetype   <- "solid"

  edges
}
