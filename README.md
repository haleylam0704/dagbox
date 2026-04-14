# dagbox

**dagbox** is a small R package for drawing publication-quality directed acyclic graphs (DAGs) with rectangular nodes in ggplot2.

## The Problem

ggplot2 has no native support for routing arrows to the edges of rectangular boxes. Drawing a segment from node center to node center buries the arrowhead under the destination box. Existing DAG packages (e.g., `ggdag`) solve this by using circular nodes, where the math is trivial. `dagbox` solves it for rectangles.

## How It Works

The core function `edge_endpoints()` computes where a line exits a rectangular bounding box using the formula:

```
t = min(half_width / |ux|,  half_height / |uy|)
```

where `(ux, uy)` is the unit direction vector. This is applied to both nodes, and the trimmed start/end points are used for the arrow segment. `dagbox_plot()` wraps this geometry in a simple interface: give it a node table and an edge table, get back a ggplot.

## Installation

```r
# install.packages("devtools")
devtools::install_github("haleylam/dagbox")
```

## Usage

```r
library(dagbox)

nodes <- data.frame(
  id     = c("X",             "Y",           "U"),
  label  = c("Treatment\n(X)", "Outcome\n(Y)", "Confounder\n(U)"),
  x      = c(1,               4,              2.5),
  y      = c(1.5,             1.5,            3),
  latent = c(FALSE,           FALSE,          TRUE)   # latent = dashed red border
)

edges <- data.frame(
  from  = c("X", "U",    "U"),
  to    = c("Y", "X",    "Y"),
  color = c("black", "red", "red")
)

dagbox_plot(nodes, edges)
```

The returned object is a standard ggplot, so you can keep adding to it with `+` — `labs()`, `annotate()`, `patchwork`, etc.

## Node columns

| Column | Required | Default | Description |
|---|---|---|---|
| `id` | yes | — | Unique identifier, referenced in edges |
| `label` | yes | — | Display text. Use `"\n"` for line breaks |
| `x`, `y` | yes | — | Center position |
| `width` | no | 1.5 | Box width |
| `height` | no | 0.70 | Box height |
| `latent` | no | FALSE | If TRUE: dashed red border (DAG convention for unobserved variables) |
| `color` | no | "black" | Border color |
| `fill` | no | "white" | Box fill |
| `text_color` | no | inherits `color` | Label color |
| `fontface` | no | "plain" | "plain", "bold", or "italic" |
| `text_size` | no | 3.0 | Label size (ggplot2 units) |
| `border_lwd` | no | 0.7 | Border line width. Set higher (e.g. 1.4) to emphasize a node |

## Edge columns

| Column | Required | Default | Description |
|---|---|---|---|
| `from` | yes | — | `id` of source node |
| `to` | yes | — | `id` of target node |
| `color` | no | "black" | Arrow color |
| `linewidth` | no | 1.0 | Arrow line width |
| `linetype` | no | "solid" | "solid" or "dashed" |

## Limitations

- **No curved arrows.** A direct path arcing over a mediator requires `geom_curve`, which doesn't support `annotate()` syntax.
- **No auto-layout.** Node positions (`x`, `y`) are always specified manually.
- **No bidirectional arrows** (`A <-> B`) natively.
- **No dagitty integration.** Structure is defined separately in dagitty; dagbox handles the visual only.

For exploratory or rough-draft DAGs, `ggdag` is still the right tool. dagbox is for when you know your layout and want clean output.

## Authorship

Code written by **Claude** (Anthropic AI), via prompting and direction by **Haley Lam** (Wake Forest University).

---

*Developed as part of a research project on quasi-experimental methods in psychology (Lam, in preparation).*
