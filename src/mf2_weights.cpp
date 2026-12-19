// Weight matrix of one level of moneca_fast2() on the sparse path.
//
// C++ counterpart of weight_matrix_sparse() (R/sparse_helpers.R) for a
// dgCMatrix whose last row and column hold the margins. The steps and the
// floating-point operations are those of the R function, in the same order,
// so that the result is the same dgCMatrix bit for bit:
//
//   1. margins: o.r.s from the last column, o.c.s from the last row, the
//      grand total from the corner cell; total.mobility (the sum of the core
//      before the small-cell reduction) is computed in R and passed in;
//   2. small-cell reduction: core cells below small_cell_reduction dropped
//      (only when small_cell_reduction > 0);
//   3. zero or non-finite grand total: empty result;
//   4. relative risk x / ((ors[i] / tt) * (ocs[j] / tt) * tm) on the
//      non-zero core cells; cells whose dense reciprocal is 0/0
//      (core(j, i) == 0 and ors[j] == 0 or ocs[i] == 0) and NaN values are
//      dropped;
//   5. transpose of the relative risks (counting sort by row, O(nnz));
//   6. symmetrisation column by column: "sum" is the union with a + b where
//      both directions exist; "min" is the intersection with min(a, b) * 2;
//   7. values below cut_off and the diagonal dropped.
//
// Stored zeros of the core are treated as absent cells.

#include <Rcpp.h>
#include <cmath>
#include <vector>

// [[Rcpp::export(name = ".mf2_weights_sparse_cpp")]]
Rcpp::List mf2_weights_sparse_cpp(Rcpp::IntegerVector p,
                                  Rcpp::IntegerVector i,
                                  Rcpp::NumericVector x,
                                  int n,
                                  double total_mobility,
                                  double cut_off,
                                  double small_cell_reduction,
                                  bool sym_min) {
  // 1. Input checks -----
  if (n < 2) {
    Rcpp::stop("n must be at least 2");
  }
  if (p.size() != static_cast<R_xlen_t>(n) + 1) {
    Rcpp::stop("p must have length n + 1");
  }
  if (p[0] != 0) {
    Rcpp::stop("p must start at 0");
  }
  const int nnz = p[n];
  if (i.size() != nnz || x.size() != nnz) {
    Rcpp::stop("i and x must have length p[n + 1]");
  }
  const int* pp = p.begin();
  const int* ip = i.begin();
  const double* xp = x.begin();
  for (int c = 0; c < n; ++c) {
    if (pp[c + 1] < pp[c]) {
      Rcpp::stop("p must be non-decreasing");
    }
    for (int k = pp[c]; k < pp[c + 1]; ++k) {
      if (ip[k] < 0 || ip[k] >= n) {
        Rcpp::stop("row index out of range");
      }
      if (k > pp[c] && ip[k] <= ip[k - 1]) {
        Rcpp::stop("row indices must be strictly increasing within a column");
      }
    }
  }

  const int nc = n - 1;  // size of the core
  Rcpp::IntegerVector empty_p(nc + 1);  // all zero
  Rcpp::List empty = Rcpp::List::create(
    Rcpp::Named("p") = empty_p,
    Rcpp::Named("i") = Rcpp::IntegerVector(0),
    Rcpp::Named("x") = Rcpp::NumericVector(0));

  // 2. Margins -----
  // o.r.s: last column, rows 0..nc-1; o.c.s: last row, columns 0..nc-1
  std::vector<double> ors(nc, 0.0), ocs(nc, 0.0);
  double tt = 0.0;
  for (int k = pp[nc]; k < pp[nc + 1]; ++k) {
    if (ip[k] < nc) {
      ors[ip[k]] = xp[k];
    } else {
      tt = xp[k];
    }
  }
  for (int c = 0; c < nc; ++c) {
    const int last = pp[c + 1] - 1;
    if (last >= pp[c] && ip[last] == nc) {
      ocs[c] = xp[last];
    }
  }

  // 3. Degenerate grand total -----
  if (!R_finite(tt) || tt == 0.0) {
    return empty;
  }

  // 4. Core after the small-cell reduction (CSC, rows sorted) -----
  const bool reduce = small_cell_reduction > 0;
  std::vector<int> cp(nc + 1, 0);
  std::vector<int> ci;
  std::vector<double> cx;
  ci.reserve(nnz);
  cx.reserve(nnz);
  for (int c = 0; c < nc; ++c) {
    for (int k = pp[c]; k < pp[c + 1]; ++k) {
      const int r = ip[k];
      if (r >= nc) {
        break;  // margin row: last entry of the column
      }
      const double v = xp[k];
      if (v == 0.0) {
        continue;
      }
      if (reduce && !(v >= small_cell_reduction)) {
        continue;
      }
      ci.push_back(r);
      cx.push_back(v);
    }
    cp[c + 1] = static_cast<int>(ci.size());
  }
  const int cnnz = cp[nc];
  if (cnnz == 0) {
    return empty;
  }

  // Transpose of the core structure: column j of the transpose lists the
  // rows r with core(j, r) != 0, i.e. the reciprocal cells of column j.
  std::vector<int> ctp(nc + 1, 0);
  std::vector<int> cti(cnnz);
  for (int k = 0; k < cnnz; ++k) {
    ++ctp[ci[k] + 1];
  }
  for (int r = 0; r < nc; ++r) {
    ctp[r + 1] += ctp[r];
  }
  {
    std::vector<int> pos(ctp.begin(), ctp.end() - 1);
    for (int c = 0; c < nc; ++c) {
      for (int k = cp[c]; k < cp[c + 1]; ++k) {
        cti[pos[ci[k]]++] = c;
      }
    }
  }

  // 5. Relative risks -----
  // Cell (r, c): reciprocal (c, r) exists iff r is a row of column c of the
  // transpose; both lists are sorted, so a two-pointer walk finds it.
  std::vector<int> rp(nc + 1, 0);
  std::vector<int> ri;
  std::vector<double> rx;
  ri.reserve(cnnz);
  rx.reserve(cnnz);
  for (int c = 0; c < nc; ++c) {
    int t = ctp[c];
    const int t_end = ctp[c + 1];
    for (int k = cp[c]; k < cp[c + 1]; ++k) {
      const int r = ci[k];
      while (t < t_end && cti[t] < r) {
        ++t;
      }
      const bool recip_core_zero = !(t < t_end && cti[t] == r);
      const bool recip_exp_zero = (ors[c] == 0.0) || (ocs[r] == 0.0);
      if (recip_core_zero && recip_exp_zero) {
        continue;
      }
      const double exp_rc = (ors[r] / tt) * (ocs[c] / tt) * total_mobility;
      const double rr = cx[k] / exp_rc;
      if (std::isnan(rr)) {
        continue;
      }
      ri.push_back(r);
      rx.push_back(rr);
    }
    rp[c + 1] = static_cast<int>(ri.size());
  }
  const int rnnz = rp[nc];
  if (rnnz == 0) {
    return empty;
  }

  // 6. Transpose of the relative risks -----
  std::vector<int> tp(nc + 1, 0);
  std::vector<int> ti(rnnz);
  std::vector<double> tx(rnnz);
  for (int k = 0; k < rnnz; ++k) {
    ++tp[ri[k] + 1];
  }
  for (int r = 0; r < nc; ++r) {
    tp[r + 1] += tp[r];
  }
  {
    std::vector<int> pos(tp.begin(), tp.end() - 1);
    for (int c = 0; c < nc; ++c) {
      for (int k = rp[c]; k < rp[c + 1]; ++k) {
        const int q = pos[ri[k]]++;
        ti[q] = c;
        tx[q] = rx[k];
      }
    }
  }

  // 7. Symmetrisation, cut-off and diagonal -----
  // a = rr(r, c) from column c of rr, b = rr(c, r) from column c of t(rr)
  Rcpp::IntegerVector out_p(nc + 1);
  std::vector<int> oi;
  std::vector<double> ox;
  oi.reserve(sym_min ? rnnz : 2 * static_cast<size_t>(rnnz));
  ox.reserve(sym_min ? rnnz : 2 * static_cast<size_t>(rnnz));
  for (int c = 0; c < nc; ++c) {
    int ka = rp[c];
    const int ka_end = rp[c + 1];
    int kb = tp[c];
    const int kb_end = tp[c + 1];
    while (ka < ka_end || kb < kb_end) {
      int r;
      double v;
      bool has;
      if (kb >= kb_end || (ka < ka_end && ri[ka] < ti[kb])) {
        // only rr(r, c)
        r = ri[ka];
        v = rx[ka];
        has = !sym_min;
        ++ka;
      } else if (ka >= ka_end || ti[kb] < ri[ka]) {
        // only rr(c, r)
        r = ti[kb];
        v = tx[kb];
        has = !sym_min;
        ++kb;
      } else {
        // both directions
        r = ri[ka];
        const double a = rx[ka];
        const double b = tx[kb];
        if (sym_min) {
          v = ((b < a) ? b : a) * 2;
        } else {
          v = a + b;
        }
        has = true;
        ++ka;
        ++kb;
      }
      if (!has || r == c || v < cut_off) {
        continue;
      }
      oi.push_back(r);
      ox.push_back(v);
    }
    out_p[c + 1] = static_cast<int>(oi.size());
  }

  return Rcpp::List::create(
    Rcpp::Named("p") = out_p,
    Rcpp::Named("i") = Rcpp::IntegerVector(oi.begin(), oi.end()),
    Rcpp::Named("x") = Rcpp::NumericVector(ox.begin(), ox.end()));
}
