# Minimal resume: bench::mark grid only for the real fixture. No profvis.
# Chunked into one bench call per scenario so that if any one run takes
# disproportionately long the earlier results are already on disk.

suppressMessages(devtools::load_all(".", quiet = TRUE))
prof_dir <- file.path("tests", "profiling", "results")

source(file.path("tests", "testthat", "helper-lake-fixture.R"))
if (!lake_fixture_available()) {
  stop(
    lake_fixture_reason(),
    "\nThe fixture is published as ",
    LAKE_FIXTURE_ID,
    "."
  )
}
mx_raw <- load_lake_profession_matrix()
n <- nrow(mx_raw)
mx <- mx_raw[1:(n - 3), 1:(n - 3)]

# The lake matrix has no totals row/column: moneca_fast() adds them itself
# (has_margins = "auto"), and moneca_fast2() is given has_margins = "auto" so
# that both implementations see the same input.
run_fast <- function(mx, overrides) {
  base_args <- list(mx = mx, segment.levels = 3, progress = FALSE)
  args <- modifyList(base_args, overrides)
  do.call(moneca_fast, args)
}

run_fast2 <- function(mx, overrides) {
  base_args <- list(mx = mx, segment.levels = 3, has_margins = "auto")
  args <- modifyList(base_args, overrides)
  do.call(moneca_fast2, args)
}

scenarios <- list(
  baseline = list(runner = run_fast, args = list()),
  sparse = list(runner = run_fast, args = list(use.sparse = TRUE)),
  maximal = list(runner = run_fast, args = list(use_maximal_cliques = TRUE)),
  min_sym = list(runner = run_fast, args = list(symmetric_method = "min")),
  # density_off (reduce_density = FALSE, no maximal cliques) is not in the
  # grid: on this matrix it exceeds the time budget of a single run (see the
  # capped entry in bench_moneca_fast_real.rds).
  deep = list(runner = run_fast, args = list(segment.levels = 5)),
  fast2_default = list(runner = run_fast2, args = list()),
  fast2_density_auto = list(
    runner = run_fast2,
    args = list(reduce_density = "auto")
  )
)

# Output goes to a new file: results of earlier runs are kept untouched.
out <- file.path(prof_dir, "bench_moneca_fast_fast2_real.rds")
rows <- if (file.exists(out)) readRDS(out) else NULL
done <- if (is.null(rows)) character() else rows$scenario

for (scen_nm in names(scenarios)) {
  if (scen_nm %in% done) {
    cat(sprintf("  already have bench %s -- skip\n", scen_nm))
    next
  }
  cat(sprintf("  bench %s ...", scen_nm))
  flush.console()
  t0 <- Sys.time()
  bm <- bench::mark(
    scenarios[[scen_nm]]$runner(mx, scenarios[[scen_nm]]$args),
    iterations = 3,
    check = FALSE,
    filter_gc = FALSE,
    memory = TRUE
  )
  dt <- as.numeric(Sys.time() - t0, units = "secs")
  row <- data.frame(
    fixture = "real_127",
    scenario = scen_nm,
    min_s = as.numeric(bm$min[[1]]),
    median_s = as.numeric(bm$median[[1]]),
    mem_alloc_b = as.numeric(bm$mem_alloc[[1]]),
    n_itr = bm$n_itr[[1]],
    n_gc = bm$n_gc[[1]],
    stringsAsFactors = FALSE
  )
  rows <- rbind(rows, row)
  saveRDS(rows, out)
  cat(sprintf(
    " median=%7.3fs mem=%6.1fMB gc=%d (elapsed %.1fs)\n",
    row$median_s,
    row$mem_alloc_b / 1024^2,
    row$n_gc,
    dt
  ))
}

# Correctness + summary
cat("\n--- Correctness guard ---\n")
r_dense <- moneca_fast(
  mx,
  segment.levels = 3,
  progress = FALSE,
  use.sparse = FALSE
)
r_sparse <- moneca_fast(
  mx,
  segment.levels = 3,
  progress = FALSE,
  use.sparse = TRUE
)
cat(sprintf(
  "  overall: sparse == dense -> %s\n",
  identical(r_dense$segment.list, r_sparse$segment.list)
))
r_fast2 <- moneca_fast2(mx, segment.levels = 3, has_margins = "auto")
r_fast_max <- moneca_fast(
  mx,
  segment.levels = 3,
  progress = FALSE,
  use_maximal_cliques = TRUE,
  reduce_density = FALSE
)
cat(sprintf(
  "  fast2 == moneca_fast(maximal, no density reduction) -> %s\n",
  identical(r_fast2$segment.list, r_fast_max$segment.list)
))
for (i in seq_along(r_dense$segment.list)) {
  ok <- identical(r_dense$segment.list[[i]], r_sparse$segment.list[[i]])
  nd <- length(r_dense$segment.list[[i]])
  ns <- length(r_sparse$segment.list[[i]])
  cat(sprintf(
    "  level %d: identical=%s  n_segments dense=%d sparse=%d\n",
    i,
    ok,
    nd,
    ns
  ))
}

summary_df <- data.frame(
  scenario = rows$scenario,
  median_s = round(rows$median_s, 4),
  mem_alloc_mb = round(rows$mem_alloc_b / 1024^2, 2),
  n_gc = rows$n_gc,
  stringsAsFactors = FALSE
)
baseline_t <- summary_df$median_s[summary_df$scenario == "baseline"]
summary_df$speedup <- round(baseline_t / summary_df$median_s, 2)
summary_df <- summary_df[order(summary_df$median_s), ]
cat("\n--- Summary ---\n")
print(summary_df, row.names = FALSE)
saveRDS(summary_df, file.path(prof_dir, "summary_moneca_fast_fast2_real.rds"))

cat("\nDone.\n")
