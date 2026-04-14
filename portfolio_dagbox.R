###############################################################################
# Portfolio 5: Building dagbox — A Package for Beautiful DAGs in ggplot2
#
# CONTINUATION FROM PORTFOLIO 4:
#   In Portfolio 4, we used dagitty to define and analyze causal structures
#   (DAGs) for the social media -> mental health relationship. We learned how
#   to specify nodes and edges, check adjustment sets, and identify collider
#   bias. But dagitty's built-in plots are basic, and ggdag (the main
#   visualization alternative) only draws circular nodes.
#
#   For a paper, we want rectangular nodes — the standard in causal inference
#   diagrams following Rohrer (2018). This portfolio documents building dagbox,
#   a small R package that makes clean rectangular-node DAGs possible with
#   a simple user interface.
#
# WHAT WE BUILD:
#   1. Identify the core problem with ggplot2 arrow drawing
#   2. Write the geometry that fixes it (edge_endpoints)
#   3. Write helper functions for defaults and validation
#   4. Write the main user-facing function (dagbox_plot)
#   5. Package it and demonstrate it on a real research figure
###############################################################################

library(ggplot2)


# ==============================================================================
# SECTION 1: The Problem
#
# Coming out of Portfolio 4, we have DAG structures we want to visualize.
# The obvious approach in ggplot2: draw boxes with annotate("rect") and
# connect them with annotate("segment"). Let's try that.
# ==============================================================================

# We'll use the simple confounding DAG from Portfolio 4:
#   SM (Social Media Use) -> MH (Mental Health)
#   U  (Unobserved Confounders) -> SM and MH

# Node centers: SM at (1, 1.5), MH at (4, 1.5), U at (2.5, 3)
# Box dimensions: width 1.5, height 0.7

naive_dag <- ggplot() +
  coord_fixed(xlim = c(0, 5), ylim = c(0.8, 2.2)) +
  theme_void() +

  # Naive: connect centers directly
  annotate("segment",
           x = 1, y = 1.5, xend = 4, yend = 1.5,
           arrow = arrow(length = unit(0.3, "cm"), type = "closed"),
           linewidth = 1) +

  # Draw boxes ON TOP (as you would in any DAG figure)
  annotate("rect", xmin=0.25, xmax=1.75, ymin=1.15, ymax=1.85,
           fill="white", color="black", linewidth=0.7) +
  annotate("text", x=1, y=1.5, label="Social Media\nUse (SM)", size=3) +

  annotate("rect", xmin=3.25, xmax=4.75, ymin=1.15, ymax=1.85,
           fill="white", color="black", linewidth=0.7) +
  annotate("text", x=4, y=1.5, label="Mental\nHealth (MH)", size=3) +

  labs(title    = "The naive approach",
       subtitle = "Arrow drawn center-to-center. The arrowhead is hidden under the MH box.")

ggsave("figures/p5_naive.png", naive_dag, width=6, height=2.8, dpi=200)

# [RMD NOTE: Show this. The arrowhead is completely invisible — buried under
# the right-hand box. This happens because annotate("segment") connects two
# exact coordinates, knowing nothing about the boxes drawn on top.
# The fix requires us to not connect centers, but connect BOX EDGES instead.]


# ==============================================================================
# SECTION 2: The Geometry
#
# We need to find where the line between two node centers exits each box's
# border, and use those exit points as the actual arrow start and end.
#
# For a rectangle centered at (cx, cy) with half-width hw and half-height hh,
# a line traveling in unit direction (ux, uy) exits the border at distance:
#
#   t = min(hw / |ux|,  hh / |uy|)
#
# from the center. The intuition: how far can you travel in direction (ux, uy)
# before you exceed the box in either dimension? Whichever you hit first is
# the border — hence the min().
#
# We add a small padding so the arrowhead sits just outside the box
# rather than touching it.
# ==============================================================================

# --- Let's see the math in action before writing the function ----------------

# Horizontal arrow: SM (1, 1.5) -> MH (4, 1.5). Both boxes: hw=0.75, hh=0.35.
dx <- 4 - 1;   dy <- 1.5 - 1.5
len <- sqrt(dx^2 + dy^2)
ux  <- dx / len;  uy <- dy / len   # unit vector = (1, 0): purely horizontal

pad <- 0.07
hw  <- 0.75;  hh <- 0.35

# How far until we exit SM's right wall? hw/|ux| = 0.75/1 = 0.75
# How far until we exit SM's top wall?   hh/|uy| = 0.35/0 = Inf (never — moving horizontally)
# So t = min(0.75, Inf) = 0.75 -> arrow starts at (1 + 0.75 + 0.07, 1.5) = (1.82, 1.5)
t1 <- min((hw + pad) / abs(ux), Inf)
cat("Horizontal arrow start:", round(1 + ux * t1, 3), round(1.5 + uy * t1, 3), "\n")
cat("Horizontal arrow end:  ", round(4 - ux * t1, 3), round(1.5 - uy * t1, 3), "\n\n")

# Diagonal arrow: SM (1, 1.5) -> U (2.5, 3). SM box: hw=0.75, hh=0.35.
dx2 <- 2.5 - 1;  dy2 <- 3 - 1.5
len2 <- sqrt(dx2^2 + dy2^2)
ux2  <- dx2 / len2;  uy2 <- dy2 / len2

t_side <- (hw + pad) / abs(ux2)   # distance to hit the side wall
t_top  <- (hh + pad) / abs(uy2)   # distance to hit the top wall
t2     <- min(t_side, t_top)       # whichever comes first

cat("Diagonal arrow (SM->U):\n")
cat("  Distance to side wall:", round(t_side, 3), "\n")
cat("  Distance to top wall: ", round(t_top,  3), "\n")
cat("  Exit at (minimum):    ", round(t2,     3), "-> top wall wins (arrow is steep)\n")
cat("  Arrow starts at:", round(1 + ux2*t2, 3), round(1.5 + uy2*t2, 3), "\n\n")

# [RMD NOTE: Walk through these outputs. For horizontal arrows, only the side
# wall matters (Inf for top wall). For diagonal arrows, the steeper the angle,
# the more likely the top wall wins. min() handles both cases automatically.]


# --- Now write this as a function --------------------------------------------

#' Compute where a directed line exits two rectangular bounding boxes
#'
#' Given two nodes defined by center coordinates and box half-dimensions,
#' returns the points where the line between them exits each box's border.
#' This is the core geometry dagbox uses to route arrows cleanly.
#'
#' @param x1,y1   Center of source node
#' @param hw1,hh1 Half-width and half-height of source node's box
#' @param x2,y2   Center of target node
#' @param hw2,hh2 Half-width and half-height of target node's box
#' @param pad     Gap between box edge and arrowhead (default 0.07)
#' @return Numeric vector: c(x_start, y_start, x_end, y_end)
edge_endpoints <- function(x1, y1, hw1, hh1,
                            x2, y2, hw2, hh2,
                            pad = 0.07) {
  dx  <- x2 - x1
  dy  <- y2 - y1
  len <- sqrt(dx^2 + dy^2)
  if (len < 1e-6) return(c(x1, y1, x2, y2))  # degenerate: same position

  ux <- dx / len   # unit vector x component
  uy <- dy / len   # unit vector y component

  # Distance to source node's border in direction (ux, uy)
  t1x <- if (abs(ux) > 1e-6) (hw1 + pad) / abs(ux) else Inf
  t1y <- if (abs(uy) > 1e-6) (hh1 + pad) / abs(uy) else Inf
  t1  <- min(t1x, t1y)

  # Distance to target node's border (traveling in reverse from target center)
  t2x <- if (abs(ux) > 1e-6) (hw2 + pad) / abs(ux) else Inf
  t2y <- if (abs(uy) > 1e-6) (hh2 + pad) / abs(uy) else Inf
  t2  <- min(t2x, t2y)

  c(x1 + ux * t1,   # start x (exits source box)
    y1 + uy * t1,   # start y
    x2 - ux * t2,   # end x   (enters target box)
    y2 - uy * t2)   # end y
}

# Quick test — should match our manual calculation above
pts <- edge_endpoints(1, 1.5, 0.75, 0.35,   # SM
                       4, 1.5, 0.75, 0.35)   # MH
cat("edge_endpoints test (horizontal):", round(pts, 3), "\n\n")


# ==============================================================================
# SECTION 3: Helper Functions
#
# edge_endpoints() handles the geometry for a single pair of nodes. We need
# two more things before we can build the main function:
#
#   node_defaults(): fills in optional styling columns so users only have to
#     specify what they want to change (color, size, etc.)
#
#   edge_defaults(): same for edges (color, linewidth, linetype)
#
# This pattern — separating defaults from the main logic — keeps dagbox_plot()
# clean and makes it easy to add new options later.
# ==============================================================================

node_defaults <- function(nodes) {
  # Check required columns exist
  required <- c("id", "label", "x", "y")
  missing  <- setdiff(required, names(nodes))
  if (length(missing) > 0)
    stop("nodes missing required columns: ", paste(missing, collapse=", "))

  # Geometry
  if (!"width"      %in% names(nodes)) nodes$width      <- 1.5
  if (!"height"     %in% names(nodes)) nodes$height     <- 0.70

  # Latent nodes (unobserved variables) get dashed red borders by DAG convention
  if (!"latent"     %in% names(nodes)) nodes$latent     <- FALSE
  if (!"color"      %in% names(nodes))
    nodes$color <- ifelse(nodes$latent, "#E41A1C", "black")
  if (!"linetype"   %in% names(nodes))
    nodes$linetype <- ifelse(nodes$latent, "dashed", "solid")

  # Text and fill
  if (!"fill"       %in% names(nodes)) nodes$fill       <- "white"
  if (!"text_color" %in% names(nodes)) nodes$text_color <- nodes$color
  if (!"fontface"   %in% names(nodes)) nodes$fontface   <- "plain"
  if (!"text_size"  %in% names(nodes)) nodes$text_size  <- 3.0
  if (!"border_lwd" %in% names(nodes)) nodes$border_lwd <- 0.7

  nodes
}

edge_defaults <- function(edges) {
  required <- c("from", "to")
  missing  <- setdiff(required, names(edges))
  if (length(missing) > 0)
    stop("edges missing required columns: ", paste(missing, collapse=", "))

  if (!"color"     %in% names(edges)) edges$color     <- "black"
  if (!"linewidth" %in% names(edges)) edges$linewidth  <- 1.0
  if (!"linetype"  %in% names(edges)) edges$linetype   <- "solid"

  edges
}

# [RMD NOTE: The latent convention (dashed red) comes from Rohrer (2018),
# the standard DAG reference in psychology. We bake it in as the default
# so users don't have to remember to set it manually.]


# ==============================================================================
# SECTION 4: The Main Function — dagbox_plot()
#
# Now we have all the pieces. dagbox_plot() takes a node data frame and an
# edge data frame, does validation, applies defaults, computes routed edge
# coordinates using edge_endpoints(), and returns a ggplot object.
#
# Because it returns a standard ggplot, users can keep adding to it with +
# just like any other ggplot2 figure.
# ==============================================================================

dagbox_plot <- function(nodes, edges,
                         xlim = NULL, ylim = NULL,
                         pad  = 0.07, arrow_size = 0.20) {

  # Apply defaults to both data frames
  nodes <- node_defaults(nodes)
  edges <- edge_defaults(edges)

  # Validate: all edge from/to ids must exist in nodes
  bad_from <- setdiff(edges$from, nodes$id)
  bad_to   <- setdiff(edges$to,   nodes$id)
  if (length(bad_from) > 0)
    stop("edges$from has unknown ids: ", paste(bad_from, collapse=", "))
  if (length(bad_to) > 0)
    stop("edges$to has unknown ids: ",   paste(bad_to,   collapse=", "))

  # Compute routed coordinates for every edge
  node_idx <- setNames(seq_len(nrow(nodes)), nodes$id)

  for (i in seq_len(nrow(edges))) {
    n1 <- nodes[node_idx[[ edges$from[i] ]], ]
    n2 <- nodes[node_idx[[ edges$to[i]   ]], ]
    pts <- edge_endpoints(n1$x, n1$y, n1$width/2, n1$height/2,
                           n2$x, n2$y, n2$width/2, n2$height/2,
                           pad = pad)
    edges$x[i]    <- pts[1];  edges$y[i]    <- pts[2]
    edges$xend[i] <- pts[3];  edges$yend[i] <- pts[4]
  }

  # Auto-compute plot limits from node positions if not supplied
  hw <- max(nodes$width) / 2;  hh <- max(nodes$height) / 2
  if (is.null(xlim)) xlim <- c(min(nodes$x) - hw*1.5, max(nodes$x) + hw*1.5)
  if (is.null(ylim)) ylim <- c(min(nodes$y) - hh*2.0, max(nodes$y) + hh*2.0)

  # Build the plot — edges first so boxes render on top and cover line ends
  p <- ggplot() +
    coord_fixed(ratio=1, xlim=xlim, ylim=ylim) +
    theme_minimal() +
    theme(panel.grid=element_blank(), axis.text=element_blank(),
          axis.title=element_blank(), axis.ticks=element_blank(),
          plot.title=element_text(face="bold"))

  for (i in seq_len(nrow(edges))) {
    e <- edges[i, ]
    p <- p + annotate("segment",
                       x=e$x, y=e$y, xend=e$xend, yend=e$yend,
                       arrow=arrow(length=unit(arrow_size, "cm"), type="closed"),
                       linewidth=e$linewidth, color=e$color, linetype=e$linetype)
  }

  for (i in seq_len(nrow(nodes))) {
    nd <- nodes[i, ]
    p <- p +
      annotate("rect",
               xmin=nd$x - nd$width/2,  xmax=nd$x + nd$width/2,
               ymin=nd$y - nd$height/2, ymax=nd$y + nd$height/2,
               fill=nd$fill, color=nd$color,
               linewidth=nd$border_lwd, linetype=nd$linetype) +
      annotate("text", x=nd$x, y=nd$y, label=nd$label,
               size=nd$text_size, fontface=nd$fontface,
               color=nd$text_color, lineheight=0.9)
  }

  p
}

# [RMD NOTE: Notice the order — edges drawn first, then nodes on top. This is
# what makes the boxes cover the raw line ends cleanly, so edge_endpoints()
# only needs to handle the arrowhead side, not both ends.]


# ==============================================================================
# SECTION 5: Does It Work? Before and After
#
# Let's reproduce the same DAG as the naive version and compare.
# ==============================================================================

nodes <- data.frame(
  id     = c("SM",                "MH",            "U"),
  label  = c("Social Media\nUse", "Mental\nHealth", "Confounders\n(U)"),
  x      = c(1,                   4,                2.5),
  y      = c(1.5,                 1.5,              3),
  latent = c(FALSE,               FALSE,            TRUE)
)

edges <- data.frame(
  from  = c("SM", "U",    "U"),
  to    = c("MH", "SM",   "MH"),
  color = c("black", "red", "red")
)

clean_dag <- dagbox_plot(nodes, edges) +
  labs(title    = "dagbox_plot()",
       subtitle = "Arrows routed to box edges. Latent node styled automatically.")

ggsave("figures/p5_clean.png", clean_dag, width=6, height=4.5, dpi=200)

# [RMD NOTE: Show naive and clean side by side here. Same DAG, same two
# data frames + one function call vs. manual annotate() calls with
# hardcoded coordinates.]


# ==============================================================================
# SECTION 6: Real Use — Collider Panel from the Paper
#
# To show this works for a real research figure, here's the collider bias
# panel from the paper appendix (Lam, in preparation). The DAG shows that
# in-person social interaction (C) is a collider — caused by both SM and MH —
# so controlling for it distorts the estimate (Twenge, 2018; Bailey et al., 2024).
#
# With dagbox_plot(), this is just a node table and an edge table.
# The orange thick border on C is one extra column (border_lwd = 1.4).
# ==============================================================================

COL_BIAS     <- "#E41A1C"
COL_COLLIDER <- "#FF7F00"

nodes_collider <- data.frame(
  id         = c("SM",                "MH",            "U",
                 "C"),
  label      = c("Social Media\nUse", "Mental\nHealth", "Unobserved\nConfounders (U)",
                 "In-Person Social\nInteraction (C)"),
  x          = c(1,    4,    2.5,  2.5),
  y          = c(1.5,  1.5,  3.0,  0.0),
  latent     = c(FALSE,FALSE,TRUE, FALSE),
  color      = c("black","black", COL_BIAS,     COL_COLLIDER),
  text_color = c("black","black", COL_BIAS,     COL_COLLIDER),
  border_lwd = c(0.7,   0.7,   0.7,          1.4),
  fontface   = c("plain","plain","italic",    "bold")
)

edges_collider <- data.frame(
  from      = c("SM",   "U",       "U",       "SM",         "MH"),
  to        = c("MH",   "SM",      "MH",      "C",          "C"),
  color     = c("black", COL_BIAS, COL_BIAS,  COL_COLLIDER, COL_COLLIDER),
  linewidth = c(1.0,    1.1,       1.1,       1.1,          1.1)
)

collider_dag <- dagbox_plot(nodes_collider, edges_collider) +
  annotate("text", x=2.5, y=-0.65,
           label="COLLIDER: controlling for C opens a spurious SM-MH path",
           size=2.5, color=COL_COLLIDER, fontface="italic", hjust=0.5) +
  labs(title    = "B. Collider Bias: In-Person Social Interaction",
       subtitle = "Thick orange border signals the collider node (C).")

ggsave("figures/p5_collider.png", collider_dag, width=7, height=5.5, dpi=200)


# ==============================================================================
# SECTION 7: Packaging
#
# The four functions above — edge_endpoints(), node_defaults(), edge_defaults(),
# and dagbox_plot() — are the core of a small R package called dagbox.
#
# Packaging means:
#   - Organizing the functions into R/ files
#   - Writing a DESCRIPTION (metadata: author, version, dependencies)
#   - Writing roxygen2 documentation above each function (@param, @return,
#     @examples) so that ?dagbox_plot works in R
#   - Running devtools::document() to auto-generate the NAMESPACE and help files
#
# The package is available at: github.com/haleylam/dagbox
# Install with: devtools::install_github("haleylam/dagbox")
#
# CRAN submission is possible but not the priority — for an academic audience,
# GitHub installation is the standard and the package as-is is usable.
# ==============================================================================

cat("\nFigures saved:\n")
cat("  figures/p5_naive.png    — the problem (arrowhead buried under box)\n")
cat("  figures/p5_clean.png    — dagbox_plot() solution\n")
cat("  figures/p5_collider.png — real research figure from Lam (in prep)\n")
