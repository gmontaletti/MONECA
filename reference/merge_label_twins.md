# Collapse Label-Twin Pairs into Super-Codes

Aggregates a mobility matrix by merging code pairs flagged as label
twins. The merge is transitive: if \`(A, B)\` and \`(B, C)\` are both in
\`twins\`, all three codes collapse into a single super-code. The result
is a smaller square mobility matrix (with margins) that can be passed
directly to \[moneca()\] or \[moneca_fast()\].

## Usage

``` r
merge_label_twins(
  mat,
  twins,
  super_code_naming = c("union", "primary", "first"),
  max_group_size = Inf
)
```

## Arguments

- mat:

  A mobility matrix in moneca format (square, with margins in the final
  row and column).

- twins:

  A \`data.frame\` as returned by \[detect_label_twins()\], already
  filtered to the pairs the caller wants to merge. Must contain at least
  the columns \`from\` and \`to\`.

- super_code_naming:

  Character; one of \`"union"\` (default; the merged code is the
  concatenation of its members joined by \`"+"\`), \`"primary"\` (the
  lexicographically smallest member name), or \`"first"\` (the first
  member encountered in the merge map).

- max_group_size:

  Positive integer scalar or \`Inf\` (default). Upper bound on the
  number of original codes allowed in any single super-code. When
  finite, merges are applied greedily in decreasing \`twin_score\` order
  and any edge whose acceptance would push the resulting component
  beyond \`max_group_size\` is dropped. Requires the \`twins\`
  data.frame to carry a \`twin_score\` column. See Details.

## Value

A square mobility matrix with margins on the super-codes. The result
carries two attributes:

- \`merge_map\`:

  Named character vector mapping every original code to its super-code
  (codes not merged map to themselves).

- \`merged_pairs\`:

  The input \`twins\` data.frame.

When \`max_group_size\` is finite and at least one pair was dropped to
honour the cap, the result also carries \`attr(., "dropped_pairs")\`, a
data.frame with the same columns as \`twins\` listing the discarded
pairs in the order they were encountered.

## Details

The default transitive closure can chain marginal reciprocities into a
single super-code that spans semantically distant occupational areas,
especially when \`twins\` is generated from a permissive \`twin_score\`
cutoff. On real Italian COB data, lowering twin_score cutoffs without
this cap chained marginal reciprocities into super-codes spanning
multiple 2-digit categories; the cap restores tractable merging at lower
cutoffs.

When \`max_group_size\` is finite the algorithm is greedy and
Kruskal-like: edges in \`twins\` are sorted by \`twin_score\` in
decreasing order (ties broken lexicographically by \`(from, to)\` for
determinism) and applied one at a time to a union-find structure
tracking component sizes. An edge is accepted only when the union of the
two component sizes does not exceed \`max_group_size\`; otherwise it is
recorded in \`dropped_pairs\` and skipped. This is equivalent to keeping
the strongest non-violating edges and is deterministic for a given
input.

## See also

\[detect_label_twins()\] for producing \`twins\`,
\[generate_mobility_data()\] for synthetic data with planted noise,
\[moneca_fast()\] for downstream clustering.

## Examples

``` r
set.seed(1)
mob <- generate_mobility_data(
  n_classes = 4,
  n_total = 2000,
  seed = 1,
  emission_noise = list(
    n_labels_per_class = 2,
    emission_strength = 0.3
  )
)
twins <- detect_label_twins(mob, reciprocity_min = 1, asymmetry_max = 0.5)
merged <- merge_label_twins(mob, twins, super_code_naming = "union")
dim(mob)
#> [1] 13 13
dim(merged)
#> [1] 4 4

# Bound the size of any super-code at 2 codes
merged_capped <- merge_label_twins(
  mob, twins,
  super_code_naming = "union",
  max_group_size = 2
)
attr(merged_capped, "dropped_pairs")
#>         from        to    rr_ij    rr_ji       asym reciprocity hierarchy_match
#> 1    Class 1 Class 1.b 5.316792 5.151099 0.01582872    5.151099              NA
#> 2    Class 4 Class 4.b 3.028337 3.248974 0.03514840    3.028337              NA
#> 3    Class 1 Class 1.a 2.942413 3.826531 0.13061386    2.942413              NA
#> 4  Class 4.a Class 4.b 1.730478 1.611604 0.03556900    1.611604              NA
#> 5    Class 3 Class 3.b 1.889684 1.642415 0.07000625    1.642415              NA
#> 6    Class 2 Class 2.a 2.095230 1.541398 0.15229294    1.541398              NA
#> 7  Class 1.a   Class 2 1.373626 1.170337 0.07991038    1.170337              NA
#> 8  Class 2.a Class 2.b 1.908397 1.110391 0.26434630    1.110391              NA
#> 9  Class 3.a Class 3.b 1.085187 1.810979 0.25060435    1.085187              NA
#> 10 Class 1.a Class 2.b 1.082251 1.917086 0.27833982    1.082251              NA
#>    twin_score
#> 1   5.0695636
#> 2   2.9218954
#> 3   2.5580929
#> 4   1.5542804
#> 5   1.5274360
#> 6   1.3066536
#> 7   1.0768152
#> 8   0.8168636
#> 9   0.8132346
#> 10  0.7810175
```
