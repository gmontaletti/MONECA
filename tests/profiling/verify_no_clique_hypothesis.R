# Fase 0 di moneca_fast2(): verifica empirica dell'ipotesi "senza cliques".
#
# Ipotesi: in find.segments() il test clique.test(P) ("esiste una clique che
# contiene P") equivale a "P è un sottografo completo del grafo"; poiché ogni
# gruppo è sempre una clique, il test su A ∪ B si riduce a "tutte le coppie
# incrociate A × B sono adiacenti". Ne segue che use_maximal_cliques TRUE e
# FALSE danno gli stessi segmenti e che l'enumerazione delle cliques non serve.
#
# Uso (dalla radice del pacchetto):
#   Rscript tests/profiling/verify_no_clique_hypothesis.R special
#   Rscript tests/profiling/verify_no_clique_hypothesis.R grid <famiglia> [n_casi]
#   Rscript tests/profiling/verify_no_clique_hypothesis.R real
#   Rscript tests/profiling/verify_no_clique_hypothesis.R full_ref [margins|raw127]
#   Rscript tests/profiling/verify_no_clique_hypothesis.R bench
#   Rscript tests/profiling/verify_no_clique_hypothesis.R profile
#   Rscript tests/profiling/verify_no_clique_hypothesis.R env
#   Rscript tests/profiling/verify_no_clique_hypothesis.R summary
#
# Ogni modalità salva una parte in tests/profiling/results/ e rigenera il
# riepilogo aggregato verify_no_clique_summary.rds. Lo script non modifica
# nulla in R/ o src/: il prototipo vive solo qui.

# 1. Setup -----

Sys.setenv(LANGUAGE = "en") # messaggi di timeout riconoscibili
suppressMessages(devtools::load_all(".", quiet = TRUE))
prof_dir <- file.path("tests", "profiling", "results")
dir.create(prof_dir, showWarnings = FALSE, recursive = TRUE)

part_file <- function(name) {
  file.path(prof_dir, sprintf("verify_no_clique_part_%s.rds", name))
}

# Scrittura atomica: più processi aggiornano il riepilogo in parallelo
save_atomic <- function(obj, path) {
  tmp <- paste0(path, ".", Sys.getpid(), ".tmp")
  saveRDS(obj, tmp)
  file.rename(tmp, path)
}

rebuild_summary <- function() {
  files <- list.files(
    prof_dir,
    pattern = "^verify_no_clique_part_.*\\.rds$",
    full.names = TRUE
  )
  parts <- lapply(files, function(f) {
    x <- readRDS(f)
    # Nel riepilogo non si portano le tabelle caso per caso della griglia
    x$cases <- NULL
    x
  })
  names(parts) <- sub(
    "^verify_no_clique_part_(.*)\\.rds$",
    "\\1",
    basename(files)
  )
  save_atomic(
    list(updated = Sys.time(), parts = parts),
    file.path(prof_dir, "verify_no_clique_summary.rds")
  )
  invisible(parts)
}

save_part <- function(name, obj) {
  save_atomic(obj, part_file(name))
  rebuild_summary()
}

# 2. Matrice di adiacenza equivalente a igraph -----

# Grafo costruito da moneca(): la matrice dei pesi di weight.matrix() con
# NA e NaN portati a 0, poi graph_from_adjacency_matrix(mode = "undirected",
# weighted = TRUE, diag = FALSE). Un arco esiste dove il peso è diverso da
# zero: restano quindi i pesi >= cut.off (compresi Inf e i pesi esattamente
# uguali a cut.off), mentre NaN non genera archi.
#
# rule = "igraph": definizione che replica il grafo attuale.
# rule = "strict": definizione ingenua (peso > cut.off), usata solo per
#   mostrare che non è equivalente.
nc_adj <- function(w, rule = "igraph", cut.off = 1) {
  if (identical(rule, "strict")) {
    adj <- !is.na(w) & w > cut.off
  } else {
    adj <- !is.na(w) & w != 0
  }
  diag(adj) <- FALSE
  adj
}

# Grafo di riferimento, costruito esattamente come in moneca()
reference_graph <- function(w) {
  g <- w
  g[is.na(g)] <- 0
  moneca_graph_from_adjacency(
    adjmatrix = g,
    mode = "undirected",
    weighted = TRUE,
    diag = FALSE
  )
}

reference_adj <- function(w) {
  a <- as.matrix(igraph::as_adjacency_matrix(
    reference_graph(w),
    sparse = FALSE
  ))
  a != 0
}

# 3. Prototipo senza cliques -----

# Estrazione e ordinamento degli archi: stesse istruzioni di find.segments()
# (triangolo inferiore, peso > cut.off, ordine decrescente, pareggi
# nell'ordine column-major di which(arr.ind = TRUE)).
nc_edges <- function(mat, cut.off) {
  mat[upper.tri(mat)] <- NA
  edge_idx <- which(!is.na(mat) & mat > cut.off, arr.ind = TRUE)
  if (nrow(edge_idx) == 0L) {
    return(NULL)
  }
  edge_weights <- mat[edge_idx]
  edge_order <- order(edge_weights, decreasing = TRUE)
  edge_idx[edge_order, , drop = FALSE]
}

# Ciclo di fusione. group[v] = id del gruppo (indice dell'arco che lo ha
# creato) oppure 0; members[[g]] = nodi del gruppo g.
# Il test "esiste una clique che contiene A ∪ B" è sostituito da
# all(adj[A, B]): A e B sono già cliques, quindi basta controllare le coppie
# incrociate.
nc_merge <- function(sorted_edges, adj, n) {
  n_edges <- nrow(sorted_edges)
  er <- sorted_edges[, 1L]
  ec <- sorted_edges[, 2L]
  group <- numeric(n)
  members <- vector("list", n_edges)
  n_tests <- 0L
  n_rejected <- 0L

  for (i in seq_len(n_edges)) {
    a <- er[i]
    b <- ec[i]
    ga <- group[a]
    gb <- group[b]

    # Entrambi liberi: nasce un gruppo, senza alcun test (come nel riferimento)
    if (ga == 0 && gb == 0) {
      group[c(a, b)] <- i
      members[[i]] <- c(a, b)
      next
    }
    # Già nello stesso gruppo: nel riferimento il test passa e non cambia nulla
    if (ga == gb) {
      next
    }

    A <- if (ga == 0) a else members[[ga]]
    B <- if (gb == 0) b else members[[gb]]

    n_tests <- n_tests + 1L
    if (!all(adj[A, B])) {
      n_rejected <- n_rejected + 1L
      next
    }

    # Vince il gruppo più numeroso; a parità l'id minore. Un nodo libero
    # non compare in table() del riferimento, quindi conta 0.
    size_a <- if (ga == 0) 0L else length(A)
    size_b <- if (gb == 0) 0L else length(B)
    if (size_a > size_b || (size_a == size_b && ga < gb)) {
      win <- ga
      lose <- gb
    } else {
      win <- gb
      lose <- ga
    }
    merged <- c(A, B)
    group[merged] <- win
    members[[win]] <- merged
    if (lose != 0) {
      members[lose] <- list(NULL)
    }
  }

  list(group = group, n_tests = n_tests, n_rejected = n_rejected)
}

# Chiusura: identica alla coda di find.segments()
nc_finalize <- function(group, mat) {
  names(group) <- rownames(mat)
  sub <- group[group == 0]
  group[group == 0] <- 1:length(sub) + max(group)
  g <- as.factor(group)
  levels(g) <- 1:nlevels(g)

  l <- levels(g)
  ud.list <- list()
  for (i in 1:length(l)) {
    ud.list[[i]] <- which(g == l[i])
  }
  list(membership = g, cliques = ud.list)
}

nc_find_segments <- function(mat, cut.off = 1, adj_rule = "igraph") {
  adj <- nc_adj(mat, rule = adj_rule, cut.off = cut.off)
  sorted_edges <- nc_edges(mat, cut.off)
  if (is.null(sorted_edges)) {
    out <- list()
    out$membership <- as.factor(rep(1, nrow(mat)))
    out$cliques <- list(1:nrow(mat))
    attr(out, "merge_stats") <- c(n_tests = 0L, n_rejected = 0L)
    return(out)
  }
  mg <- nc_merge(sorted_edges, adj, nrow(mat))
  out <- nc_finalize(mg$group, mat)
  attr(out, "merge_stats") <- c(
    n_tests = mg$n_tests,
    n_rejected = mg$n_rejected
  )
  out
}

# Aggregazione: identica a segment.matrix() di moneca()
nc_segment_matrix <- function(mx, segments) {
  groups.1 <- c(segments$membership, length(segments$membership) + 1)
  mx.2_r <- rowsum(mx, groups.1)
  mx.2_r_t <- t(mx.2_r)
  mx.2_rc_t <- rowsum(mx.2_r_t, groups.1)
  t(mx.2_rc_t)
}

# Diagnostica di un livello: contenuto della matrice dei pesi e confronto
# di adj con il grafo igraph costruito dal codice attuale.
nc_level_diag <- function(w, cut.off, segments) {
  lt <- w[lower.tri(w)]
  proc <- lt[!is.na(lt) & lt > cut.off]
  g <- reference_graph(w)
  mc <- suppressWarnings(igraph::max_cliques(g))
  ms <- attr(segments, "merge_stats")
  data.frame(
    n = nrow(w),
    n_graph_edges = igraph::ecount(g),
    n_proc_edges = length(proc),
    n_inf = sum(is.infinite(lt)),
    n_nan = sum(is.nan(lt)),
    n_eq_cut = sum(!is.na(lt) & lt == cut.off),
    n_ties = sum(duplicated(proc)),
    adj_ok = identical(unname(nc_adj(w)), unname(reference_adj(w))),
    clique_bound = sum(2^lengths(mc)),
    n_tests = ms[["n_tests"]],
    n_rejected = ms[["n_rejected"]]
  )
}

# moneca() livello per livello, senza cliques. mx_topo (facoltativo) è la
# matrice da cui ricavare la topologia quando si vuole replicare
# moneca_fast(reduce_density = ...): l'aggregazione di mat.list resta su mx.
moneca_noclique <- function(
  mx,
  segment.levels = 3,
  cut.off = 1,
  small.cell.reduction = 0,
  mx_topo = NULL,
  adj_rule = "igraph",
  diagnostics = FALSE
) {
  diag_rows <- list()

  make_segments <- function(m) {
    if (!is.matrix(m)) {
      m <- as.matrix(m)
    }
    w <- weight.matrix(m, cut.off, small.cell.reduction = small.cell.reduction)
    seg <- nc_find_segments(w, cut.off = cut.off, adj_rule = adj_rule)
    if (diagnostics) {
      diag_rows[[length(diag_rows) + 1L]] <<- nc_level_diag(w, cut.off, seg)
    }
    seg
  }

  level.down <- function(level.current, level.below) {
    a <- unlist(lapply(level.current, length))
    level.current <- level.current[a > 1]
    ud <- list()
    if (length(level.current) == 0) {
      return(ud)
    }
    for (i in 1:length(level.current)) {
      d <- level.current[[i]]
      ud[[i]] <- unlist(level.below[d])
    }
    ud
  }

  create.segments <- function(out.put, mx) {
    seg.list <- list()
    seg.list[[1]] <- as.list(1:(nrow(mx) - 1))
    level.current <- out.put[[1]]$segments$cliques
    a <- unlist(lapply(level.current, length))
    seg.list[[2]] <- level.current[a > 1]
    actual.levels <- min(segment.levels, length(out.put))
    if (actual.levels > 1) {
      for (n in 2:actual.levels) {
        current <- n
        below <- n
        if (current > length(out.put)) {
          break
        }
        level.current <- out.put[[current]]$segments$cliques
        for (i in 1:(n - 1)) {
          below <- below - 1
          level.below <- out.put[[below]]$segments$cliques
          level.current <- level.down(level.current, level.below)
        }
        if (length(level.current) > 0) {
          seg.list[[n + 1]] <- level.current
        }
      }
    }
    seg.list
  }

  mat.list <- list()
  mat.list[[1]] <- mx
  topo <- if (is.null(mx_topo)) mx else mx_topo
  segments <- make_segments(topo)
  mx.2g <- nc_segment_matrix(mx, segments)
  topo.2g <- if (is.null(mx_topo)) NULL else nc_segment_matrix(topo, segments)
  mat.list[[2]] <- mx.2g
  out.put <- list()
  out.put[[1]] <- list(segments = segments, mat = mx.2g)

  if (segment.levels > 1) {
    for (i in 2:segment.levels) {
      segments <- make_segments(if (is.null(topo.2g)) mx.2g else topo.2g)
      mx.2g <- nc_segment_matrix(mx.2g, segments)
      if (!is.null(topo.2g)) {
        topo.2g <- nc_segment_matrix(topo.2g, segments)
      }
      mat.list[[i + 1]] <- mx.2g
      out.put[[i]] <- list(segments = segments, mat = mx.2g)
      if (length(segments$cliques) <= 1) {
        break
      }
    }
  }

  segment.list <- create.segments(out.put, mx)
  out <- list(
    segment.list = segment.list,
    mat.list = mat.list,
    small.cell.reduction = small.cell.reduction
  )
  class(out) <- "moneca"
  if (diagnostics) {
    attr(out, "diag") <- do.call(rbind, diag_rows)
  }
  out
}

# 4. Esecuzione protetta e confronto -----

# Esegue una funzione con limite di tempo, senza output a video
run_guarded <- function(fun, limit = 20) {
  t0 <- proc.time()[["elapsed"]]
  sink(nullfile())
  on.exit(
    {
      setTimeLimit(elapsed = Inf)
      sink()
    },
    add = TRUE
  )
  res <- tryCatch(
    {
      setTimeLimit(elapsed = limit)
      r <- suppressWarnings(fun())
      setTimeLimit(elapsed = Inf)
      list(status = "ok", res = r, msg = "")
    },
    error = function(e) {
      setTimeLimit(elapsed = Inf)
      msg <- conditionMessage(e)
      st <- if (grepl("time limit", msg)) "timeout" else "error"
      list(status = st, res = NULL, msg = msg)
    }
  )
  res$time <- proc.time()[["elapsed"]] - t0
  res
}

# "same": segment.list identico e mat.list equivalente
# "seg_diff" / "mat_diff": divergenza
compare_results <- function(x, y) {
  if (!identical(x$segment.list, y$segment.list)) {
    return("seg_diff")
  }
  if (length(x$mat.list) != length(y$mat.list)) {
    return("mat_diff")
  }
  for (k in seq_along(x$mat.list)) {
    eq <- all.equal(x$mat.list[[k]], y$mat.list[[k]], tolerance = 1e-10)
    if (!isTRUE(eq)) {
      return("mat_diff")
    }
  }
  "same"
}

compare_runs <- function(a, b) {
  if (a$status == "timeout" || b$status == "timeout") {
    return("timeout")
  }
  if (a$status == "skipped" || b$status == "skipped") {
    return("skipped")
  }
  if (a$status == "error" && b$status == "error") {
    return("both_error")
  }
  if (a$status == "error" || b$status == "error") {
    return("one_error")
  }
  compare_results(a$res, b$res)
}

# 5. Generatori di matrici -----

add_margins <- function(core) {
  rs <- rowSums(core)
  cs <- colSums(core)
  rbind(cbind(core, rs), c(cs, sum(core)))
}

set_names <- function(mx, named = TRUE) {
  if (named) {
    nm <- c(paste0("c", seq_len(nrow(mx) - 1L)), "Total")
    dimnames(mx) <- list(nm, nm)
  } else {
    dimnames(mx) <- NULL
  }
  mx
}

random_core <- function(n, density, values) {
  core <- matrix(0, n, n)
  mask <- matrix(stats::runif(n * n) < density, n, n)
  core[mask] <- values(sum(mask))
  core
}

# Ogni generatore restituisce la tavola con i totali in ultima riga/colonna
gen_family <- function(family, n, density, cut.off, scr) {
  switch(
    family,
    # Dati sintetici del pacchetto
    gen = {
      generate_mobility_data(
        n_classes = n,
        n_total = sample(c(2000, 10000, 50000), 1),
        immobility_strength = stats::runif(1, 0.2, 0.8),
        class_clustering = stats::runif(1, 0.05, 0.6),
        noise_level = stats::runif(1, 0.02, 0.4)
      )
    },
    # Conteggi di Poisson con densità controllata
    pois = {
      lambda <- sample(c(1, 5, 30), 1)
      add_margins(random_core(n, density, function(k) {
        1 + stats::rpois(k, lambda)
      }))
    },
    # Interi piccoli, margini veri: pareggi occasionali
    small_int = {
      top <- if (scr > 0) 8L else 3L
      core <- random_core(n, density, function(k) {
        sample.int(top, k, replace = TRUE)
      })
      if (stats::runif(1) < 0.5) {
        core <- core + t(core)
      }
      add_margins(core)
    },
    # Margini piatti e atteso potenza di due: pesi esatti, molti pareggi e
    # molti pesi esattamente uguali a cut.off
    flat_pow2 = {
      top <- if (scr > 0) 8L else 3L
      core <- random_core(n, density, function(k) {
        sample.int(top, k, replace = TRUE)
      })
      e_exp <- log2(if (scr > 0) 8 / cut.off else 2 / cut.off)
      m_exp <- ceiling(log2(max(sum(core), 2)))
      if ((m_exp - e_exp) %% 2 != 0) {
        m_exp <- m_exp + 1
      }
      core[1, 1] <- core[1, 1] + (2^m_exp - sum(core))
      total <- 2^((m_exp - e_exp) / 2)
      rbind(cbind(core, rep(1, n)), c(rep(1, n), total))
    },
    # Righe e/o colonne interamente nulle, margini veri: 0/0 = NaN
    nan_margin = {
      lambda <- sample(c(1, 5, 30), 1)
      core <- random_core(n, density, function(k) 1 + stats::rpois(k, lambda))
      z <- sample.int(n, sample.int(max(1L, n %/% 4L), 1))
      what <- sample(c("row", "col", "both"), 1)
      if (what %in% c("row", "both")) {
        core[z, ] <- 0
      }
      if (what %in% c("col", "both")) {
        core[, z] <- 0
      }
      add_margins(core)
    },
    # Totali di riga azzerati con celle positive: x/0 = Inf (e 0/0 = NaN)
    inf_margin = {
      lambda <- sample(c(1, 5, 30), 1)
      core <- random_core(n, density, function(k) 1 + stats::rpois(k, lambda))
      mx <- add_margins(core)
      z <- sample.int(n, sample.int(max(1L, n %/% 4L), 1))
      what <- sample(c("row", "col", "both"), 1)
      if (what %in% c("row", "both")) {
        mx[z, n + 1L] <- 0
      }
      if (what %in% c("col", "both")) {
        mx[n + 1L, z] <- 0
      }
      mx
    },
    # Struttura a blocchi
    block = {
      k <- sample(2:6, 1)
      memb <- sample.int(k, n, replace = TRUE)
      same <- outer(memb, memb, "==")
      l_in <- stats::runif(1, 5, 50)
      l_out <- stats::runif(1, 0.05, 2)
      core <- matrix(stats::rpois(n * n, ifelse(same, l_in, l_out)), n, n)
      core[matrix(stats::runif(n * n) >= density, n, n)] <- 0
      add_margins(core)
    },
    stop("famiglia sconosciuta: ", family)
  )
}

families <- c(
  "gen",
  "pois",
  "small_int",
  "flat_pow2",
  "nan_margin",
  "inf_margin",
  "block"
)

make_case <- function(family, seed) {
  set.seed(seed)
  n <- sample(5:40, 1)
  density <- stats::runif(1, 0.1, 0.9)
  cut.off <- sample(c(0.5, 1, 2), 1)
  scr <- sample(c(0, 5), 1)
  levels <- sample(2:4, 1)
  named <- stats::runif(1) < 0.8
  mx <- gen_family(family, n, density, cut.off, scr)
  mx <- set_names(as.matrix(mx), named)
  list(
    mx = mx,
    n = n,
    density = density,
    cut.off = cut.off,
    scr = scr,
    levels = levels
  )
}

# 6. Griglia -----

run_case <- function(family, seed, limit = 20, max_bound = 2e5) {
  cs <- make_case(family, seed)
  args <- list(
    mx = cs$mx,
    segment.levels = cs$levels,
    cut.off = cs$cut.off,
    small.cell.reduction = cs$scr
  )

  proto <- run_guarded(
    function() do.call(moneca_noclique, c(args, list(diagnostics = TRUE))),
    limit
  )
  dg <- if (proto$status == "ok") attr(proto$res, "diag") else NULL
  if (!is.null(dg)) {
    attr(proto$res, "diag") <- NULL
  }
  strict <- run_guarded(
    function() do.call(moneca_noclique, c(args, list(adj_rule = "strict"))),
    limit
  )

  ref_max <- run_guarded(
    function() do.call(moneca, c(args, list(use_maximal_cliques = TRUE))),
    limit
  )
  # Tutte le cliques: si salta quando la stima del loro numero è troppo alta
  # (il riferimento scorre l'intera lista a ogni test fallito)
  bound <- if (is.null(dg)) NA_real_ else max(dg$clique_bound)
  if (!is.na(bound) && bound > max_bound) {
    ref_all <- list(status = "skipped", res = NULL, msg = "bound", time = 0)
  } else {
    ref_all <- run_guarded(
      function() do.call(moneca, c(args, list(use_maximal_cliques = FALSE))),
      limit
    )
  }

  sum_or_na <- function(x) if (is.null(dg)) NA_real_ else sum(x)
  data.frame(
    family = family,
    seed = seed,
    n = cs$n,
    density = cs$density,
    cut.off = cs$cut.off,
    scr = cs$scr,
    levels = cs$levels,
    proto_status = proto$status,
    ref_max_status = ref_max$status,
    ref_all_status = ref_all$status,
    proto_vs_max = compare_runs(proto, ref_max),
    proto_vs_all = compare_runs(proto, ref_all),
    max_vs_all = compare_runs(ref_max, ref_all),
    strict_vs_max = compare_runs(strict, ref_max),
    n_levels_run = if (is.null(dg)) NA_integer_ else nrow(dg),
    n_segments_l2 = if (proto$status == "ok") {
      length(proto$res$segment.list[[2]])
    } else {
      NA_integer_
    },
    n_graph_edges = sum_or_na(dg$n_graph_edges),
    n_proc_edges = sum_or_na(dg$n_proc_edges),
    n_inf = sum_or_na(dg$n_inf),
    n_nan = sum_or_na(dg$n_nan),
    n_eq_cut = sum_or_na(dg$n_eq_cut),
    n_ties = sum_or_na(dg$n_ties),
    n_tests = sum_or_na(dg$n_tests),
    n_rejected = sum_or_na(dg$n_rejected),
    adj_ok = if (is.null(dg)) NA else all(dg$adj_ok),
    clique_bound = bound,
    t_proto = proto$time,
    t_ref_max = ref_max$time,
    t_ref_all = ref_all$time,
    msg = paste(
      unique(c(proto$msg, ref_max$msg, ref_all$msg)),
      collapse = " | "
    ),
    stringsAsFactors = FALSE
  )
}

summarise_family <- function(cases) {
  cnt <- function(x, v) sum(x == v, na.rm = TRUE)
  div <- c("seg_diff", "mat_diff", "one_error")
  list(
    family = cases$family[1],
    n_cases = nrow(cases),
    proto_vs_max = table(cases$proto_vs_max),
    proto_vs_all = table(cases$proto_vs_all),
    max_vs_all = table(cases$max_vs_all),
    strict_vs_max = table(cases$strict_vs_max),
    divergences_proto = sum(
      cases$proto_vs_max %in% div | cases$proto_vs_all %in% div
    ),
    divergences_max_vs_all = sum(cases$max_vs_all %in% div),
    skipped_all_bound = cnt(cases$ref_all_status, "skipped"),
    timeout_max = cnt(cases$ref_max_status, "timeout"),
    timeout_all = cnt(cases$ref_all_status, "timeout"),
    cases_with_inf = sum(cases$n_inf > 0, na.rm = TRUE),
    cases_with_nan = sum(cases$n_nan > 0, na.rm = TRUE),
    cases_with_eq_cut = sum(cases$n_eq_cut > 0, na.rm = TRUE),
    cases_with_ties = sum(cases$n_ties > 0, na.rm = TRUE),
    cases_with_rejections = sum(cases$n_rejected > 0, na.rm = TRUE),
    cases_trivial = sum(cases$n_proc_edges == 0, na.rm = TRUE),
    adj_mismatch = sum(!cases$adj_ok, na.rm = TRUE),
    n_range_all_compared = range(cases$n[cases$ref_all_status == "ok"]),
    total_tests = sum(cases$n_tests, na.rm = TRUE),
    total_rejected = sum(cases$n_rejected, na.rm = TRUE),
    divergent_cases = cases[
      cases$proto_vs_max %in%
        div |
        cases$proto_vs_all %in% div |
        cases$max_vs_all %in% div,
      ,
      drop = FALSE
    ],
    seconds = sum(cases$t_proto + cases$t_ref_max + cases$t_ref_all)
  )
}

# seed_offset e max_bound permettono lotti distinti della stessa famiglia:
# il lotto "gridwide" (max_bound = 2e5, semi 1..) è stato interrotto per il
# tempo dopo 50-100 casi per famiglia; il lotto principale usa semi 50001..
# e max_bound = 5e4.
run_grid <- function(
  family,
  n_cases = 400L,
  seed_offset = 50000L,
  max_bound = 5e4
) {
  rows <- vector("list", n_cases)
  fam_id <- match(family, families)
  for (k in seq_len(n_cases)) {
    seed <- fam_id * 100000L + seed_offset + k
    rows[[k]] <- run_case(family, seed, max_bound = max_bound)
    if (k %% 50L == 0L || k == n_cases) {
      cases <- do.call(rbind, rows[seq_len(k)])
      sm <- summarise_family(cases)
      sm$cases <- cases
      save_atomic(sm, part_file(paste0("grid_", family)))
      cat(sprintf(
        "[%s] %d/%d  divergenze proto=%d  max_vs_all=%d  saltati=%d  timeout=%d\n",
        family,
        k,
        n_cases,
        sm$divergences_proto,
        sm$divergences_max_vs_all,
        sm$skipped_all_bound,
        sm$timeout_max + sm$timeout_all
      ))
      flush.console()
    }
  }
  rebuild_summary()
  invisible(sm)
}

# 7. Casi speciali: Inf, NaN, peso uguale a cut.off -----

run_special <- function() {
  out <- list()

  # 7.1 Tipi di peso, uno per arco, contro igraph
  w <- matrix(NA_real_, 7, 7)
  put <- function(w, i, j, v) {
    w[i, j] <- v
    w[j, i] <- v
    w
  }
  w <- put(w, 2, 1, Inf)
  w <- put(w, 3, 1, NaN)
  w <- put(w, 4, 1, 1) # uguale a cut.off = 1
  w <- put(w, 5, 1, 1 + 1e-12)
  w <- put(w, 6, 1, 0) # può restare solo con cut.off <= 0
  w <- put(w, 7, 1, 3.5)
  ref <- reference_adj(w)
  out$weight_types <- data.frame(
    peso = c("Inf", "NaN", "== cut.off", "cut.off + 1e-12", "0", "3.5", "NA"),
    arco_igraph = c(
      ref[2, 1],
      ref[3, 1],
      ref[4, 1],
      ref[5, 1],
      ref[6, 1],
      ref[7, 1],
      ref[3, 2]
    ),
    adj_proto = {
      a <- nc_adj(w)
      c(a[2, 1], a[3, 1], a[4, 1], a[5, 1], a[6, 1], a[7, 1], a[3, 2])
    },
    processato = {
      e <- nc_edges(w, 1)
      has <- function(i, j) any(e[, 1] == i & e[, 2] == j)
      c(
        has(2, 1),
        has(3, 1),
        has(4, 1),
        has(5, 1),
        has(6, 1),
        has(7, 1),
        has(3, 2)
      )
    }
  )

  # 7.2 Matrici di pesi casuali con tutti i tipi mescolati
  set.seed(1)
  n_rand <- 500L
  ok <- logical(n_rand)
  for (k in seq_len(n_rand)) {
    n <- sample(2:25, 1)
    vals <- sample(
      c(NA, NaN, Inf, 0, 0.5, 1, 2, 2.5, 7),
      n * n,
      replace = TRUE
    )
    m <- matrix(vals, n, n)
    m[upper.tri(m)] <- t(m)[upper.tri(m)]
    diag(m) <- NA
    ok[k] <- identical(unname(nc_adj(m)), unname(reference_adj(m)))
  }
  out$random_weight_matrices <- c(n = n_rand, adj_identical = sum(ok))

  # 7.3 Attraverso weight.matrix(): x/0 e 0/0
  core <- matrix(c(0, 4, 2, 3, 0, 5, 1, 6, 0), 3, 3, byrow = TRUE)
  mx <- add_margins(core)
  mx_inf <- mx
  mx_inf[1, 4] <- 0 # totale di riga nullo con celle positive
  w_inf <- weight.matrix(mx_inf, cut.off = 1)
  core_nan <- core
  core_nan[1, ] <- 0
  w_nan <- weight.matrix(add_margins(core_nan), cut.off = 1)
  out$weight_matrix_inf <- w_inf
  out$weight_matrix_nan <- w_nan
  out$weight_matrix_adj_ok <- c(
    inf = identical(unname(nc_adj(w_inf)), unname(reference_adj(w_inf))),
    nan = identical(unname(nc_adj(w_nan)), unname(reference_adj(w_nan)))
  )

  # 7.4 Esempio minimo: l'arco di peso uguale a cut.off non viene processato
  # ma conta nel test di clique. Con adj "strict" il risultato cambia.
  w3 <- matrix(NA_real_, 3, 3, dimnames = list(letters[1:3], letters[1:3]))
  w3 <- put(w3, 2, 1, 3)
  w3 <- put(w3, 3, 1, 2)
  w3 <- put(w3, 3, 2, 1) # == cut.off
  ref_seg <- function(w, maximal) {
    g <- reference_graph(w)
    cl <- if (maximal) moneca_max_cliques(g) else moneca_cliques(g)
    r <- NULL
    utils::capture.output(r <- find.segments(w, cl, cut.off = 1))
    r
  }
  out$eq_cut_example <- list(
    w = w3,
    reference_all = ref_seg(w3, FALSE)$cliques,
    reference_max = ref_seg(w3, TRUE)$cliques,
    proto_igraph = unclass(nc_find_segments(w3, 1))$cliques,
    proto_strict = unclass(nc_find_segments(w3, 1, adj_rule = "strict"))$cliques
  )

  # 7.5 Esempio minimo con Inf e NaN sullo stesso grafo
  w4 <- matrix(NA_real_, 4, 4, dimnames = list(letters[1:4], letters[1:4]))
  w4 <- put(w4, 2, 1, Inf)
  w4 <- put(w4, 3, 1, Inf)
  w4 <- put(w4, 3, 2, NaN)
  w4 <- put(w4, 4, 1, 5)
  w4 <- put(w4, 4, 2, 4)
  r_all <- ref_seg(w4, FALSE)
  r_max <- ref_seg(w4, TRUE)
  p4 <- nc_find_segments(w4, 1)
  attr(p4, "merge_stats") <- NULL
  out$inf_nan_example <- list(
    w = w4,
    reference_all = r_all$cliques,
    proto = p4$cliques,
    identical_all = identical(r_all, p4),
    identical_max = identical(r_max, p4)
  )

  save_part("special", out)
  print(out)
  invisible(out)
}

# 8. Matrice reale -----

# La matrice del lake (130 x 130) NON contiene totali: sono 130 professioni.
# Il ritaglio a 127 x 127 di profile_moneca_fast_real*.R toglie le tre
# professioni delle forze armate e lascia 127 professioni senza margini.
# - moneca_fast() se ne accorge (has_margins = "auto") e aggiunge i totali;
# - moneca() no: tratta la 127-esima professione come riga/colonna dei totali.
# Si costruiscono quindi due varianti:
#   "margins": 127 professioni + totali veri (quello che vede moneca_fast());
#   "raw127" : il ritaglio così com'è (quello che vede moneca()), con margini
#              incoerenti e quindi pesi Inf e NaN.
load_real_matrix <- function() {
  source(file.path("tests", "testthat", "helper-lake-fixture.R"), local = TRUE)
  if (!lake_fixture_available()) {
    message(lake_fixture_reason())
    return(NULL)
  }
  mx_raw <- as.matrix(load_lake_profession_matrix())
  n <- nrow(mx_raw)
  mx_raw[1:(n - 3), 1:(n - 3)]
}

# Stessa costruzione dei margini di moneca_fast()
add_margins_like_fast <- function(core) {
  rs <- rowSums(core)
  cs <- colSums(core)
  mx <- rbind(cbind(core, rs), c(cs, sum(core)))
  nm <- c(rownames(core), "Total")
  rownames(mx) <- nm
  colnames(mx) <- nm
  mx
}

# Ripiego quando il lake non è raggiungibile
synthetic_dense_matrix <- function(n = 120, density = 0.8, seed = 2026) {
  set.seed(seed)
  core <- random_core(n, density, function(k) 1 + stats::rpois(k, 20))
  set_names(add_margins(core))
}

get_real_or_synthetic <- function(variant = "margins") {
  raw <- load_real_matrix()
  if (is.null(raw)) {
    return(list(mx = synthetic_dense_matrix(), source = "synthetic_120_d0.8"))
  }
  if (identical(variant, "raw127")) {
    list(mx = raw, source = "lake_real_raw127")
  } else {
    list(mx = add_margins_like_fast(raw), source = "lake_real_127_margins")
  }
}

run_real <- function() {
  out <- list()
  for (variant in c("margins", "raw127")) {
    inp <- get_real_or_synthetic(variant)
    mx <- inp$mx
    cat("sorgente:", inp$source, " dim:", dim(mx), "\n")
    core <- mx[-nrow(mx), -ncol(mx)]

    t_proto <- system.time(
      proto <- moneca_noclique(mx, segment.levels = 3, diagnostics = TRUE)
    )[["elapsed"]]
    dg <- attr(proto, "diag")
    attr(proto, "diag") <- NULL
    ref <- run_guarded(
      function() moneca(mx, segment.levels = 3, use_maximal_cliques = TRUE),
      limit = 600
    )
    out[[variant]] <- list(
      source = inp$source,
      dim = dim(mx),
      count_density = mean(core > 0),
      margins_consistent = isTRUE(all.equal(
        unname(mx[-nrow(mx), ncol(mx)]),
        unname(rowSums(core))
      )),
      diag = dg,
      t_proto = t_proto,
      t_ref_max = ref$time,
      ref_max_status = ref$status,
      ref_max_msg = ref$msg,
      proto_vs_ref_max = if (ref$status == "ok") {
        compare_results(proto, ref$res)
      } else {
        ref$status
      },
      n_segments = lengths(proto$segment.list)
    )
    if (inp$source == "synthetic_120_d0.8") {
      break
    }
  }
  save_part("real", out)
  print(out)
  invisible(out)
}

# 9. moneca() completa in un processo separato con guardiano -----

run_full_ref <- function(variant = "margins", max_seconds = 600, max_rss_gb = 6) {
  inp <- get_real_or_synthetic(variant)
  ref_name <- if (identical(variant, "raw127")) {
    "moneca_reference_real_raw127.rds"
  } else {
    "moneca_reference_real.rds"
  }
  ref_path <- file.path(normalizePath(prof_dir), ref_name)
  if (file.exists(ref_path)) {
    file.remove(ref_path)
  }
  root <- normalizePath(".")

  child <- callr::r_bg(
    function(root, mx, ref_path) {
      setwd(root)
      suppressMessages(devtools::load_all(".", quiet = TRUE))
      sink(nullfile())
      res <- moneca(mx, segment.levels = 3)
      sink()
      saveRDS(res, ref_path)
      TRUE
    },
    args = list(root = root, mx = inp$mx, ref_path = ref_path),
    stdout = nullfile(),
    stderr = nullfile()
  )
  on.exit(
    if (child$is_alive()) {
      child$kill_tree()
    },
    add = TRUE
  )

  t0 <- Sys.time()
  peak <- 0
  outcome <- "completed"
  trace <- NULL
  repeat {
    Sys.sleep(0.5)
    if (!child$is_alive()) {
      break
    }
    rss <- tryCatch(child$get_memory_info()[["rss"]], error = function(e) NA)
    el <- as.numeric(Sys.time() - t0, units = "secs")
    if (!is.na(rss)) {
      peak <- max(peak, rss)
      trace <- rbind(trace, c(seconds = el, rss_gb = rss / 1024^3))
    }
    if (!is.na(rss) && rss > max_rss_gb * 1024^3) {
      outcome <- "killed_memory"
      child$kill_tree()
      break
    }
    if (el > max_seconds) {
      outcome <- "killed_time"
      child$kill_tree()
      break
    }
  }
  elapsed <- as.numeric(Sys.time() - t0, units = "secs")
  child$wait(5000)
  if (outcome == "completed" && !file.exists(ref_path)) {
    outcome <- "child_failed"
  }

  out <- list(
    source = inp$source,
    outcome = outcome,
    elapsed_s = elapsed,
    peak_rss_gb = peak / 1024^3,
    limits = c(seconds = max_seconds, rss_gb = max_rss_gb),
    child_alive_after = child$is_alive(),
    rss_trace = trace
  )
  if (outcome == "completed") {
    ref <- readRDS(ref_path)
    proto <- moneca_noclique(inp$mx, segment.levels = 3)
    out$proto_vs_full_ref <- compare_results(proto, ref)
  }
  save_part(paste0("full_ref_", variant), out)
  print(out[setdiff(names(out), "rss_trace")])
  print(utils::tail(trace, 8))
  invisible(out)
}

# 10. Tempi con bench::mark -----

# Topologia ridotta come la costruisce moneca_fast() con reduce_density = "auto"
reduced_topology <- function(mx) {
  red <- reduce_density(mx, verbose = FALSE)
  topo <- unclass(red)
  attributes(topo) <- attributes(topo)[c("dim", "dimnames")]
  topo
}

run_bench <- function(iterations = 3L) {
  # Matrice con i margini: è l'ingresso effettivo di moneca_fast() e lo stesso
  # ingresso viene dato al prototipo, così i quattro scenari sono confrontabili
  inp <- get_real_or_synthetic("margins")
  mx <- inp$mx

  exprs <- list(
    fast_default = function() {
      moneca_fast(mx, segment.levels = 3, progress = FALSE)
    },
    fast_maximal = function() {
      moneca_fast(
        mx,
        segment.levels = 3,
        progress = FALSE,
        use_maximal_cliques = TRUE
      )
    },
    fast_noreduce_maximal = function() {
      moneca_fast(
        mx,
        segment.levels = 3,
        progress = FALSE,
        reduce_density = FALSE,
        use_maximal_cliques = TRUE
      )
    },
    noclique = function() moneca_noclique(mx, segment.levels = 3)
  )

  rows <- NULL
  results <- list()
  for (nm in names(exprs)) {
    f <- exprs[[nm]]
    cat("bench", nm, "...\n")
    flush.console()
    results[[nm]] <- f()
    bm <- bench::mark(
      f(),
      iterations = iterations,
      check = FALSE,
      filter_gc = FALSE,
      memory = FALSE
    )
    rows <- rbind(
      rows,
      data.frame(
        scenario = nm,
        min_s = as.numeric(bm$min[[1]]),
        median_s = as.numeric(bm$median[[1]]),
        n_itr = bm$n_itr[[1]],
        n_gc = bm$n_gc[[1]],
        stringsAsFactors = FALSE
      )
    )
    print(rows)
    save_part("bench", list(source = inp$source, timings = rows))
  }
  rows$ratio_vs_noclique <- rows$median_s /
    rows$median_s[rows$scenario == "noclique"]

  # Coerenza dei risultati
  fd <- results$fast_default
  checks <- list(
    margins_added_by_fast = fd$margins_added,
    fast_input_identical = identical(fd$mat.list[[1]], mx),
    density_reduction_applied = !is.null(fd$density_reduction),
    density_reduction = fd$density_reduction,
    noclique_vs_fast_noreduce_maximal = compare_results(
      results$noclique,
      results$fast_noreduce_maximal
    ),
    fast_default_vs_fast_maximal = identical(
      fd$segment.list,
      results$fast_maximal$segment.list
    ),
    fast_default_vs_fast_noreduce = identical(
      fd$segment.list,
      results$fast_noreduce_maximal$segment.list
    ),
    n_segments = lapply(results, function(r) lengths(r$segment.list))
  )
  if (!is.null(fd$density_reduction)) {
    topo <- reduced_topology(mx)
    checks$reduce_density_seconds <- system.time(
      reduce_density(mx, verbose = FALSE)
    )[["elapsed"]]
    nc_red <- moneca_noclique(
      mx,
      segment.levels = 3,
      mx_topo = topo,
      diagnostics = TRUE
    )
    checks$reduced_diag <- attr(nc_red, "diag")
    attr(nc_red, "diag") <- NULL
    checks$noclique_reduced_vs_fast_default <- compare_results(nc_red, fd)
    checks$noclique_reduced_vs_fast_maximal <- compare_results(
      nc_red,
      results$fast_maximal
    )
    bm <- bench::mark(
      moneca_noclique(mx, segment.levels = 3, mx_topo = topo),
      iterations = max(iterations, 10L),
      check = FALSE,
      filter_gc = FALSE,
      memory = FALSE
    )
    checks$noclique_reduced_median_s <- as.numeric(bm$median[[1]])
  }
  out <- list(source = inp$source, timings = rows, checks = checks)
  save_part("bench", out)
  print(out)
  invisible(out)
}

# 11. Profilo del prototipo -----

run_profile <- function(seconds = 20) {
  inp <- get_real_or_synthetic()
  mx <- inp$mx
  prof_out <- tempfile(fileext = ".out")
  reps <- 0L
  Rprof(prof_out, interval = 0.002)
  t0 <- proc.time()[["elapsed"]]
  while (proc.time()[["elapsed"]] - t0 < seconds) {
    moneca_noclique(mx, segment.levels = 3)
    reps <- reps + 1L
  }
  Rprof(NULL)
  sp <- summaryRprof(prof_out)
  bt <- sp$by.total
  share <- function(fn) {
    key <- sprintf("\"%s\"", fn)
    if (key %in% rownames(bt)) bt[key, "total.pct"] else 0
  }
  self <- function(fn) {
    key <- sprintf("\"%s\"", fn)
    if (key %in% rownames(sp$by.self)) sp$by.self[key, "self.pct"] else 0
  }
  phases <- c(
    weight_matrix_total = share("weight.matrix"),
    weight_matrix_gc = share("gc"),
    adj = share("nc_adj"),
    edges_extract_sort = share("nc_edges"),
    merge_loop = share("nc_merge"),
    finalize = share("nc_finalize"),
    aggregation = share("nc_segment_matrix"),
    create_segments = share("create.segments")
  )
  out <- list(
    source = inp$source,
    reps = reps,
    seconds = seconds,
    per_run_ms = 1000 * seconds / reps,
    sampling_time = sp$sampling.time,
    n_samples = sp$sampling.time / sp$sample.interval,
    phases_pct_of_total = phases,
    merge_loop_self_pct = self("nc_merge"),
    by_self_top = utils::head(sp$by.self, 15)
  )
  save_part("profile", out)
  print(out)
  invisible(out)
}

# Tempi diretti delle fasi al primo livello (il più costoso), per separare
# il costo di gc() dentro weight.matrix() dal lavoro vero e proprio
run_phase_timing <- function(reps = 50L) {
  inp <- get_real_or_synthetic("margins")
  mx <- inp$mx
  med <- function(expr_fun, k = reps) {
    stats::median(vapply(
      seq_len(k),
      function(i) system.time(expr_fun())[["elapsed"]],
      numeric(1)
    ))
  }
  w <- weight.matrix(mx, 1)
  adj <- nc_adj(w)
  edges <- nc_edges(w, 1)
  seg <- nc_find_segments(w, 1)
  bm <- bench::mark(
    weight_matrix = weight.matrix(mx, 1),
    gc_only = gc(verbose = FALSE),
    adj = nc_adj(w),
    edges = nc_edges(w, 1),
    merge = nc_merge(edges, adj, nrow(w)),
    find_segments_total = nc_find_segments(w, 1),
    aggregation = nc_segment_matrix(mx, seg),
    min_iterations = reps,
    check = FALSE,
    filter_gc = FALSE,
    memory = FALSE
  )
  out <- list(
    source = inp$source,
    level1_median_ms = stats::setNames(
      1000 * as.numeric(bm$median),
      as.character(bm$expression)
    ),
    n_itr = bm$n_itr
  )
  save_part("phase_timing", out)
  print(out)
  invisible(out)
}

# 12. Ambiente -----

run_env <- function() {
  status <- tryCatch(
    {
      txt <- utils::capture.output(
        st <- renv::status(),
        type = "output"
      )
      list(synchronized = st$synchronized, output = txt)
    },
    error = function(e) list(error = conditionMessage(e))
  )
  out <- list(
    r_version = R.version.string,
    lib_paths = .libPaths(),
    renv_status = status,
    rcpp_available = requireNamespace("Rcpp", quietly = TRUE),
    rcpp_version = tryCatch(
      as.character(utils::packageVersion("Rcpp")),
      error = function(e) NA
    ),
    rcpp_path = tryCatch(find.package("Rcpp"), error = function(e) NA),
    igraph_version = as.character(utils::packageVersion("igraph")),
    igraph_path = find.package("igraph"),
    has_build_tools = tryCatch(
      pkgbuild::has_build_tools(debug = FALSE),
      error = function(e) NA
    ),
    rcpp_compiles = tryCatch(
      {
        f <- Rcpp::cppFunction("int nc_probe(int x) { return x + 1; }")
        f(41L) == 42L
      },
      error = function(e) conditionMessage(e)
    )
  )
  save_part("env", out)
  print(out)
  invisible(out)
}

# 13. Esecuzione -----

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) >= 1L) args[[1]] else "none"

if (mode == "special") {
  run_special()
} else if (mode == "grid") {
  n_cases <- if (length(args) >= 3L) as.integer(args[[3]]) else 400L
  run_grid(args[[2]], n_cases)
} else if (mode == "real") {
  run_real()
} else if (mode == "full_ref") {
  run_full_ref(if (length(args) >= 2L) args[[2]] else "margins")
} else if (mode == "bench") {
  run_bench()
} else if (mode == "profile") {
  run_profile()
} else if (mode == "phase_timing") {
  run_phase_timing()
} else if (mode == "env") {
  run_env()
} else if (mode == "summary") {
  str(rebuild_summary(), max.level = 2)
}
