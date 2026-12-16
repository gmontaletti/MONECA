# Hierarchical Circular Layout for MONECA Segments

Produces a single \`ggplot\` object in which each top-level MONECA
segment occupies a non-overlapping circular region, and each region is
recursively subdivided into its children all the way down to individual
base nodes. The result eliminates the hull-overlap artefact of
\`plot_moneca_ggraph()\` because the layout is constructed top-down:
parent regions are partitioned first, then each child is placed strictly
inside its parent.

Three label tiers are drawn: \* \*\*Top tier\*\* – top-level segment
labels (bold, large). \* \*\*Sub tier\*\* – labels from \`top_level -
1\` at sub-region centroids (plain, smaller). When \`top_level == 2\`
the sub tier coincides with leaf (level-1) node names, which is
documented as graceful degradation. \* \*\*Leaf tier\*\* – base-node
names, drawn only when \`show_node_labels = TRUE\`.

## Usage

``` r
plot_moneca_hierarchical(
  segments,
  top_level = NULL,
  levels_to_show = NULL,
  layout = c("circle_pack", "fr_pack", "stress_pack"),
  sub_layout = c("fr", "stress", "kk"),
  region_padding = 0.15,
  region_shape = c("hull", "circle", "auto"),
  region_radius = c("sqrt", "linear", "equal"),
  show_edges = c("leaf", "top", "none"),
  show_node_labels = FALSE,
  label_levels = NULL,
  label_size_top = 6,
  label_size_sub = 3.5,
  label_size_leaf = 2,
  node_size = "total",
  node_color = "segment",
  node_alpha = 0.85,
  edge_alpha = 0.4,
  edge_color = "grey55",
  stroke_top = 1.2,
  alpha_top = 0.25,
  color_palette = "okabe-ito",
  theme_style = c("void", "minimal", "classic"),
  title = NULL,
  seed = NULL,
  ...
)
```

## Arguments

- segments:

  A \`moneca\` object returned by \[moneca()\] or \[moneca_fast()\].

- top_level:

  Integer. The highest segmentation level to use as the outer partition.
  Defaults to \`meta\$n_levels\`. Must be \`\>= 2\`.

- levels_to_show:

  Integer vector. Which levels to render as filled regions. Defaults to
  \`seq_len(top_level)\`.

- layout:

  Character. Meta-graph layout method for placing child circles inside
  their parent. One of \`"circle_pack"\` (uses \`packcircles\` if
  installed, otherwise falls back to \`"fr_pack"\`), \`"fr_pack"\` (FR
  layout on the meta-adjacency graph), or \`"stress_pack"\`
  (stress-based layout via \`ggraph::create_layout\`). Default
  \`"circle_pack"\`.

- sub_layout:

  Character. Layout algorithm used for positioning base nodes inside
  each leaf-level region. One of \`"fr"\` (Fruchterman–Reingold),
  \`"stress"\`, or \`"kk"\` (Kamada–Kawai). Default \`"fr"\`.

- region_padding:

  Numeric in \[0, 1). Fraction of a region's radius reserved as padding
  between the region boundary and its children. Default \`0.15\`.

- region_shape:

  Character. How regions are drawn: \`"circle"\` draws exact circles
  (strict non-overlap guarantee); \`"hull"\` draws smoothed convex hulls
  over leaf nodes (matches the aesthetic of \`plot_moneca_ggraph()\`);
  \`"auto"\` uses circles for the top level and hulls for sub-levels.
  Default \`"hull"\`.

- region_radius:

  Character. How child-circle radii are sized: \`"sqrt"\`
  (area-proportional to member count), \`"linear"\` (radius proportional
  to member count), \`"equal"\` (all children get the same radius).
  Default \`"sqrt"\`.

- show_edges:

  Character. Which edges to draw: \`"leaf"\` renders base-level edges
  from \`base_weights\`; \`"top"\` renders edges between top-level
  region centroids; \`"none"\` suppresses edges entirely. Default
  \`"leaf"\`.

- show_node_labels:

  Logical. Whether to draw base-node name labels (leaf tier). Default
  \`FALSE\`. When \`TRUE\`, level 1 is added to \`label_levels\` (if
  \`label_levels\` is \`NULL\`).

- label_levels:

  Integer vector, character (\`"all"\` / \`"none"\`), or \`NULL\`.
  Selects which segment-hierarchy levels receive labels. \`NULL\`
  (default) preserves prior behaviour: top tier (\`top_level\`) + sub
  tier (\`top_level - 1\`), with leaf tier added when \`show_node_labels
  = TRUE\`. \`"all"\` is shorthand for \`seq_len(top_level)\`.
  \`"none"\` suppresses every label. An explicit integer vector like
  \`c(top_level, top_level - 2L)\` lets you skip intermediate tiers.
  Sizes for intermediate levels interpolate linearly between
  \`label_size_sub\` and \`label_size_leaf\`.

- label_size_top:

  Numeric. Font size for top-tier labels (level \`top_level\`). Default
  \`6\`.

- label_size_sub:

  Numeric. Font size for sub-tier labels (level \`top_level - 1\`).
  Default \`3.5\`.

- label_size_leaf:

  Numeric. Font size for leaf-tier labels (level 1 base nodes). Default
  \`2\`.

- node_size:

  Character or numeric. \`"total"\` sizes nodes by marginal total from
  the mobility matrix; \`"mobility"\` by off-diagonal mobility rate; a
  single number uses a fixed size. Default \`"total"\`.

- node_color:

  Character. \`"segment"\` colours nodes by their top-level segment; any
  valid colour string applies a fixed colour. Default \`"segment"\`.

- node_alpha:

  Numeric in \[0, 1\]. Node opacity. Default \`0.85\`.

- edge_alpha:

  Numeric in \[0, 1\]. Edge opacity. Default \`0.4\`.

- edge_color:

  Character. Edge colour. Default \`"grey55"\`.

- stroke_top:

  Numeric. Stroke width of the outermost (top-level) region boundary.
  Inner levels scale proportionally. Default \`1.2\`.

- alpha_top:

  Numeric. Fill alpha of the outermost region. Inner levels scale
  proportionally. Default \`0.25\`.

- color_palette:

  Character. Colour palette name. Supports \`"okabe-ito"\` (CVD-safe
  default), viridis families, and any RColorBrewer qualitative palette.
  Default \`"okabe-ito"\`.

- theme_style:

  Character. \`ggplot2\` theme base: \`"void"\`, \`"minimal"\`, or
  \`"classic"\`. Default \`"void"\`.

- title:

  Character or \`NULL\`. Plot title. Default \`NULL\`.

- seed:

  Integer or \`NULL\`. Random seed for reproducible non-deterministic
  layouts (FR, stress, KK). When non-\`NULL\` the current
  \`.Random.seed\` is saved before and restored after each layout call.
  Default \`NULL\`.

- ...:

  Additional arguments (currently unused, reserved for future
  extensions).

## Value

A \`ggplot\` object. Print it or pass it to \`ggsave()\`.

## Details

Hierarchical Circular Layout for MONECA Segments

\*\*Algorithm overview\*\* — The canvas is treated as a unit circle
centred at the origin. The top-level segments partition this space via
\`.hp_meta_layout()\`, which assigns each segment a non-overlapping
sub-circle with radius proportional to its member count (controlled by
\`region_radius\`). Each sub-circle is then recursively partitioned in
the same way, down to individual base nodes.

\*\*\`segment.edges()\` is not used\*\* for meta-adjacency. That
function returns a base-node × base-node matrix, not a segment × segment
matrix. The inter-segment meta-adjacency is built internally by
aggregating \`base_weights\` (the level-1 relative-risk matrix) across
group member pairs.

\*\*\`top_level == 2\` degradation\*\* — When \`top_level == 2\` the sub
tier (\`top_level - 1 == 1\`) refers to individual base nodes, so
sub-tier labels repeat the leaf-node names. This is expected behaviour.

\*\*Hull vs. circle\*\* — Convex hulls (\`region_shape = "hull"\`) may
expand slightly outside the bounding circle due to
\`ggforce::geom_shape(expand)\`. Use \`region_shape = "circle"\` for a
strict non-overlap guarantee.

\*\*\`packcircles\`\*\* — When \`layout = "circle_pack"\` and
\`packcircles\` is not installed, a \`message()\` is emitted and the
function falls back to \`layout = "fr_pack"\` automatically.

## See also

\[plot_moneca_ggraph()\] for the standard network layout, \[moneca()\]
for the clustering algorithm.

## Examples

``` r
if (FALSE) { # \dontrun{
mob <- generate_mobility_data(n_classes = 10, seed = 42)
seg <- moneca(mob, segment.levels = 3)
p <- plot_moneca_hierarchical(seg, seed = 1)
print(p)

# Explicit top level with circle regions
p2 <- plot_moneca_hierarchical(
  seg,
  top_level    = 3,
  region_shape = "circle",
  layout       = "fr_pack",
  title        = "Hierarchical segments",
  seed         = 42
)
print(p2)
} # }
```
