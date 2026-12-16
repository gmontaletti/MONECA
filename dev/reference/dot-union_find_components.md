# Union-Find Closure Over a Set of Twin Pairs

Internal helper that groups a list of code pairs into connected
components using a simple integer-indexed union-find. Pairs \`(A, B)\`
and \`(B, C)\` collapse \`A, B, C\` into a single component.

## Usage

``` r
.union_find_components(codes, pairs_from, pairs_to)
```

## Arguments

- codes:

  Character vector of all codes (universe of the union-find).

- pairs_from:

  Character vector of "from" endpoints (same length as \`pairs_to\`);
  all entries must be in \`codes\`.

- pairs_to:

  Character vector of "to" endpoints.

## Value

Integer vector of component ids, one per code in \`codes\`.
