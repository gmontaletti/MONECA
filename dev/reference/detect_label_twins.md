# Detect Candidate Label-Twin Code Pairs

Scores every pair \`(i, j)\` of observed codes for the joint signature
of label mobility: high bidirectional relative risk, low directional
asymmetry, and (optionally) a shared position in a code hierarchy.
Returns the ranked pairs as a \`data.frame\` for downstream merging or
inspection.

## Usage

``` r
detect_label_twins(
  x,
  hierarchy = NULL,
  hierarchy_bonus = 1.5,
  reciprocity_min = NULL,
  asymmetry_max = 0.3,
  score_threshold = NULL
)
```

## Arguments

- x:

  Either a mobility matrix in moneca format (square, with the final row
  and column carrying margins) or a \`moneca\` object as returned by
  \[moneca()\] or \[moneca_fast()\]. For a \`moneca\` object the
  underlying matrix \`x\$mat.list\[\[1\]\]\` is used.

- hierarchy:

  Optional named character vector mapping each observed code (names) to
  its parent in an external hierarchy (values). For example, a 2-digit
  CP2011 parent for each 3-digit code. When supplied, pairs that share a
  parent receive a hierarchy bonus on their twin score.

- hierarchy_bonus:

  Numeric multiplier applied to \`twin_score\` when both codes of a pair
  share the same parent in \`hierarchy\`. Default \`1.5\`.

- reciprocity_min:

  Minimum value of \`pmin(RR_ij, RR_ji)\` for a pair to be retained
  (default \`NULL\`, treated as \`1.0\`, i.e. both directions stronger
  than expected by chance).

- asymmetry_max:

  Maximum value of the pairwise asymmetry \`\|RR_ij - RR_ji\| / (RR_ij +
  RR_ji)\` for a pair to be retained. Default \`0.3\`.

- score_threshold:

  Optional minimum \`twin_score\`. If \`NULL\`, all pairs that pass the
  \`reciprocity_min\` and \`asymmetry_max\` filters are returned.

## Value

A \`data.frame\` sorted by \`twin_score\` (descending) with columns:

- from, to:

  Names of the two observed codes (\`from\` \< \`to\` lexicographically
  by row-major index in the original matrix).

- rr_ij, rr_ji:

  Asymmetric relative risks from \[weight.matrix()\] with \`symmetric =
  FALSE\` and \`cut.off = 0\`.

- asym:

  Pairwise asymmetry in \`\[0, 1\]\`.

- reciprocity:

  \`pmin(rr_ij, rr_ji)\`.

- hierarchy_match:

  \`TRUE\` when both codes share a parent in \`hierarchy\`, \`FALSE\`
  otherwise, or \`NA\` when \`hierarchy\` is \`NULL\`.

- twin_score:

  Composite score; see Details.

The input parameters are carried in \`attr(., "params")\`.

## Details

For every pair \`(i, j)\` with \`i \< j\` the function computes:

\$\$\text{reciprocity}\_{ij} = \min(RR\_{ij}, RR\_{ji})\$\$
\$\$\text{asym}\_{ij} = \frac{\|RR\_{ij} - RR\_{ji}\|}{RR\_{ij} +
RR\_{ji}}\$\$ \$\$\text{twin\\score}\_{ij} = \text{reciprocity}\_{ij}
\cdot (1 - \text{asym}\_{ij}) \cdot \text{hierarchy\\factor}\_{ij}\$\$

where \`hierarchy_factor\` equals \`hierarchy_bonus\` when both codes
share a parent in \`hierarchy\` and \`1\` otherwise (or always \`1\`
when \`hierarchy\` is \`NULL\`). The score is therefore high when both
directions are strong and balanced, and is boosted when external
evidence (the code hierarchy) suggests the two codes are close.

Pairs with \`pmin(RR_ij, RR_ji) \< reciprocity_min\` or with \`asym \>
asymmetry_max\` are dropped. \`RR\` values that come back as \`NA\` from
\[weight.matrix()\] (e.g. the masked diagonal) are treated as \`0\` and
will normally fail the reciprocity floor.

## See also

\[compute_asymmetry_scores()\] for the underlying asymmetry measure,
\[weight.matrix()\] for the relative-risk construction,
\[generate_mobility_data()\] for synthetic data with planted label
noise, \[merge_label_twins()\] for collapsing detected pairs.

## Examples

``` r
set.seed(1)
mob <- generate_mobility_data(
  n_classes = 4,
  n_total = 2000,
  seed = 1,
  emission_noise = list(
    n_labels_per_class = 2,
    emission_strength = 0.25,
    twin_naming = "suffix"
  )
)
twins <- detect_label_twins(mob, reciprocity_min = 1, asymmetry_max = 0.5)
head(twins)
#>        from        to    rr_ij    rr_ji        asym reciprocity hierarchy_match
#> 1 Class 1.a Class 1.b 5.405405 5.434783 0.002710027    5.405405              NA
#> 2   Class 1 Class 1.b 3.861004 4.893657 0.117954678    3.861004              NA
#> 3   Class 4 Class 4.b 3.311258 3.110097 0.031326847    3.110097              NA
#> 4   Class 4 Class 4.a 2.968714 3.220917 0.040745996    2.968714              NA
#> 5   Class 1 Class 1.a 2.976190 3.896104 0.133858268    2.976190              NA
#> 6   Class 3 Class 3.a 1.988457 2.168175 0.043236376    1.988457              NA
#>   twin_score
#> 1   5.390757
#> 2   3.405580
#> 3   3.012668
#> 4   2.847751
#> 5   2.577803
#> 6   1.902484
```
