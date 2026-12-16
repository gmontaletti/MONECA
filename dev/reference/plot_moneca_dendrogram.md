# Plot MONECA Results as a Dendrogram

Creates a dendrogram visualization of the hierarchical clustering
produced by \[moneca()\] or \[moneca_fast()\]. The default \`style =
"elbow"\` renders classic L-shaped branches, making it straightforward
to read: (a) each leaf's horizontal position, (b) the exact level at
which two nodes merge, and (c) the path from any leaf up to its
top-level cluster.

The legacy curved-branch look is still reachable via \`style =
"curved"\`, but that style is deprecated and will emit a warning.

## Usage

``` r
plot_moneca_dendrogram(
  segments,
  top_level = NULL,
  height_method = c("level", "uniform", "mobility", "segments"),
  style = c("elbow", "curved"),
  color_by = c("top_segment", "level", "none"),
  show_labels = c("leaves", "both", "internal", "none"),
  highlight = NULL,
  label_size_leaf = 2.8,
  label_size_internal = 3,
  leaf_angle = NULL,
  leaf_label_position = c("below", "on_axis"),
  level_guides = TRUE,
  level_axis_labels = TRUE,
  branch_width = 0.7,
  highlight_width = 1.6,
  color_palette = "okabe-ito",
  theme_style = c("minimal", "void", "classic"),
  title = NULL,
  subtitle = NULL,
  vertical = TRUE,
  ...
)
```

## Arguments

- segments:

  A \`moneca\` object returned by \[moneca()\] or \[moneca_fast()\].

- top_level:

  Integer. The highest segmentation level to include. Defaults to
  \`meta\$n_levels\`. Must be \`\>= 2\`.

- height_method:

  Character. How to assign y-axis positions to levels. One of:

  \`"level"\`

  :   Default. Integer level number (1, 2, ...). Makes "at level k"
      directly readable on the axis.

  \`"uniform"\`

  :   Equally spaced positions in \[0, 1\].

  \`"mobility"\`

  :   Heights derived from mobility-reduction rates.

  \`"segments"\`

  :   Heights derived from the log count of segments.

- style:

  Character. Branch style. One of \`"elbow"\` (default, L-shaped
  branches) or \`"curved"\` (deprecated legacy curves).

- color_by:

  Character. How to colour branches. One of:

  \`"top_segment"\`

  :   Default. Every branch inherits the colour of its top-level
      ancestor cluster.

  \`"level"\`

  :   Each segmentation level gets a distinct colour.

  \`"none"\`

  :   All branches in neutral grey.

- show_labels:

  Character. Which text labels to render. One of:

  \`"leaves"\`

  :   Default. Labels for base nodes only.

  \`"both"\`

  :   Labels for both leaves and internal join points.

  \`"internal"\`

  :   Labels for internal join points only.

  \`"none"\`

  :   No labels.

- highlight:

  Character or integer. Name or 1-based index of a leaf whose path to
  the root should be highlighted in a thicker, dark stroke. \`NULL\`
  (default) disables highlighting.

- label_size_leaf:

  Numeric. Font size for leaf labels. Default \`2.8\`.

- label_size_internal:

  Numeric. Font size for internal-node labels. Default \`3\`.

- leaf_angle:

  Numeric or \`NULL\`. Rotation angle for leaf labels in degrees. When
  \`NULL\` (default), automatically set to 90 if \`n \> 20\`, 45 if \`n
  \> 10\`, else 0.

- leaf_label_position:

  Character. One of \`"below"\` (default, \`geom_text\` below the leaf
  row) or \`"on_axis"\` (axis tick labels instead of \`geom_text\`).

- level_guides:

  Logical. Whether to draw dashed horizontal guide lines at each level
  height. Default \`TRUE\`.

- level_axis_labels:

  Logical. Whether to replace numeric axis ticks with level labels
  (\`L1\`, \`L2\`, ...) on both sides of the y-axis. Default \`TRUE\`.

- branch_width:

  Numeric. \`linewidth\` for normal branches. Default \`0.7\`.

- highlight_width:

  Numeric. \`linewidth\` for the highlighted path. Default \`1.6\`.

- color_palette:

  Character. CVD-safe palette name. Default \`"okabe-ito"\`. Also
  accepts RColorBrewer names or viridis options.

- theme_style:

  Character. ggplot2 base theme. One of \`"minimal"\` (default),
  \`"void"\`, or \`"classic"\`.

- title:

  Character. Plot title. Default \`NULL\`.

- subtitle:

  Character. Plot subtitle. Default \`NULL\`.

- vertical:

  Logical. When \`TRUE\` (default), leaves are on the x-axis and levels
  grow upward. When \`FALSE\`, \`coord_flip()\` is applied.

- ...:

  Reserved for future use.

## Value

A \`ggplot\` object.

## Details

\## Elbow algorithm For each parent–child pair the function emits two
line segments: a vertical leg from the child's x-position up to the
parent's y-height, and one horizontal bar at the parent's y-height
spanning the full x-range of its children. Every edge satisfies \`x ==
xend OR y == yend\`; no diagonal lines are produced.

\## Leaf ordering A DFS from the top level assigns x-positions so that
every top-level cluster's leaves occupy a contiguous, crossing-free
x-range.

\## Colour continuity When \`color_by = "top_segment"\`, every branch on
the path from a leaf to its top ancestor is painted with the ancestor's
colour, giving full visual continuity from root to leaf.

\## Large hierarchies For \`n \> 40\` nodes consider setting
\`leaf_angle = 90\` and \`leaf_label_position = "on_axis"\`. Beyond ~60
nodes the layout may become crowded; \[plot_moneca_hierarchical()\]
offers a circle-packing alternative.

## See also

\[moneca()\], \[moneca_fast()\], \[plot_moneca_ggraph()\],
\[plot_stair_ggraph()\], \[plot_moneca_hierarchical()\]

## Examples

``` r
if (FALSE) { # \dontrun{
library(moneca)
mob <- generate_mobility_data(n_classes = 10, seed = 42)
seg <- moneca(mob, segment.levels = 3)

# Default elbow dendrogram
plot_moneca_dendrogram(seg)

# Level-number y-axis, both labels, highlight one leaf
plot_moneca_dendrogram(
  seg,
  height_method = "level",
  show_labels = "both",
  highlight = "Class_3"
)

# Horizontal orientation, coloured by level
plot_moneca_dendrogram(seg, vertical = FALSE, color_by = "level")

# Legacy curved style (deprecated)
plot_moneca_dendrogram(seg, style = "curved")
} # }
```
