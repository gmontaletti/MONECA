// Merge loop of moneca_fast2() on the sparse path.
//
// C++ counterpart of the R function .mf2_merge() (R/moneca_fast2.R) when the
// adjacency is the structure of a symmetric dgCMatrix. The semantics are the
// same: edges are processed in the given order; group[v] is the rank of the
// edge that created the group of node v, 0 for a free node; two groups merge
// when every cross pair is adjacent; the larger group keeps its id (a free
// node counts as size 0) and, on equal size, the smaller id wins.

#include <Rcpp.h>
#include <algorithm>
#include <vector>

// Adjacency test: node b (0-based) is a structural entry of column a.
// Row indices within each CSC column are sorted, so a binary search suffices.
static inline bool mf2_adjacent(const int* p, const int* idx, int a, int b) {
  return std::binary_search(idx + p[a], idx + p[a + 1], b);
}

// [[Rcpp::export(name = ".mf2_merge_sparse_cpp")]]
Rcpp::IntegerVector mf2_merge_sparse_cpp(Rcpp::IntegerVector edge_row,
                                         Rcpp::IntegerVector edge_col,
                                         int n,
                                         Rcpp::IntegerVector p,
                                         Rcpp::IntegerVector i) {
  const R_xlen_t n_edges = edge_row.size();
  if (edge_col.size() != n_edges) {
    Rcpp::stop("edge_row and edge_col must have the same length");
  }
  if (p.size() != n + 1) {
    Rcpp::stop("p must have length n + 1");
  }
  const int* pp = p.begin();
  const int* ip = i.begin();

  // Number of off-diagonal neighbours of each node: a quick rejection when a
  // node has fewer neighbours than the nodes it must be adjacent to.
  std::vector<int> degree(n);
  for (int c = 0; c < n; ++c) {
    int d = pp[c + 1] - pp[c];
    if (mf2_adjacent(pp, ip, c, c)) {
      --d;
    }
    degree[c] = d;
  }

  Rcpp::IntegerVector group(n);  // initialised to 0: all nodes free
  std::vector<std::vector<int> > members(n_edges + 1);  // indexed by group id
  std::vector<int> single_a(1), single_b(1);

  for (R_xlen_t e = 0; e < n_edges; ++e) {
    const int a = edge_row[e] - 1;
    const int b = edge_col[e] - 1;
    if (a < 0 || a >= n || b < 0 || b >= n) {
      Rcpp::stop("edge index out of range");
    }
    const int ga = group[a];
    const int gb = group[b];
    const int id = static_cast<int>(e + 1);

    // Both nodes free: a new group is created without any test
    if (ga == 0 && gb == 0) {
      group[a] = id;
      group[b] = id;
      members[id].assign({a, b});
      continue;
    }
    // Already in the same group: nothing changes
    if (ga == gb) {
      continue;
    }

    single_a[0] = a;
    single_b[0] = b;
    const std::vector<int>& nodes_a = (ga == 0) ? single_a : members[ga];
    const std::vector<int>& nodes_b = (gb == 0) ? single_b : members[gb];

    // Completeness: every node of nodes_a adjacent to every node of nodes_b;
    // exit on the first missing pair.
    const int n_b = static_cast<int>(nodes_b.size());
    bool complete = true;
    for (std::size_t s = 0; s < nodes_a.size() && complete; ++s) {
      const int u = nodes_a[s];
      if (degree[u] < n_b) {
        complete = false;
        break;
      }
      for (int t = 0; t < n_b; ++t) {
        if (!mf2_adjacent(pp, ip, u, nodes_b[t])) {
          complete = false;
          break;
        }
      }
    }
    if (!complete) {
      continue;
    }

    // A free node counts as size 0, as in the reference implementation
    const int size_a = (ga == 0) ? 0 : static_cast<int>(nodes_a.size());
    const int size_b = (gb == 0) ? 0 : static_cast<int>(nodes_b.size());
    int win, lose;
    if (size_a > size_b || (size_a == size_b && ga < gb)) {
      win = ga;
      lose = gb;
    } else {
      win = gb;
      lose = ga;
    }

    // Merged members in the order c(nodes_a, nodes_b)
    std::vector<int> merged;
    merged.reserve(nodes_a.size() + nodes_b.size());
    merged.insert(merged.end(), nodes_a.begin(), nodes_a.end());
    merged.insert(merged.end(), nodes_b.begin(), nodes_b.end());
    for (std::size_t s = 0; s < merged.size(); ++s) {
      group[merged[s]] = win;
    }
    if (lose != 0) {
      std::vector<int>().swap(members[lose]);
    }
    members[win].swap(merged);
  }

  return group;
}
