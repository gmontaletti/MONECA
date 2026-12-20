# Test della matrice reale datore x datore distribuita in inst/extdata
#
# employer_matrix_lombardia.rds è prodotta da
# data-raw/employer_matrix_lombardia.R: transizioni chiuse con più di 8 giorni
# di pausa fra i 10.000 datori con più avviamenti di residenti in Lombardia
# (2016-2026), dgCMatrix con la riga e la colonna dei totali, "Total".
# Le etichette sono "D<rango> – <gruppo ATECO>" e non contengono
# identificativi. I test leggono solo il file distribuito.

# 1. Helper -----

extdata_employer_path <- function() {
  system.file("extdata", "employer_matrix_lombardia.rds", package = "moneca")
}

read_employer_matrix <- function() {
  path <- extdata_employer_path()
  skip_if(path == "", "employer_matrix_lombardia.rds non installata")
  readRDS(path)
}

# 2. Presenza e struttura -----

test_that("la matrice datore x datore è installata con il pacchetto", {
  path <- extdata_employer_path()
  expect_true(nzchar(path))
  expect_true(file.exists(path))
})

test_that("la matrice datore x datore è una dgCMatrix di conteggi interi", {
  skip_if_not_installed("Matrix")
  em <- read_employer_matrix()
  expect_s4_class(em, "dgCMatrix")
  expect_identical(nrow(em), ncol(em))
  expect_lte(nrow(em), 10001L)
  expect_gt(nrow(em), 9000L)
  expect_identical(rownames(em), colnames(em))
  expect_false(anyDuplicated(rownames(em)) > 0)
  expect_false(anyNA(em@x))
  expect_true(all(em@x > 0))
  expect_true(all(em@x == round(em@x)))
})

# 3. Margini -----

test_that("la matrice datore x datore ha i totali nell'ultima riga e colonna", {
  skip_if_not_installed("Matrix")
  em <- read_employer_matrix()
  n <- nrow(em)
  core <- em[-n, -n]
  expect_identical(rownames(em)[n], "Total")
  expect_identical(colnames(em)[n], "Total")
  expect_equal(unname(em[n, -n]), unname(Matrix::colSums(core)))
  expect_equal(unname(em[-n, n]), unname(Matrix::rowSums(core)))
  expect_equal(em[n, n], sum(core))
  # Nessun nodo ha totale nullo sia in riga sia in colonna
  vuoti <- Matrix::rowSums(core) == 0 & Matrix::colSums(core) == 0
  expect_false(any(vuoti))
})

# 4. Etichette e riservatezza -----

test_that("le etichette sono rango e gruppo ATECO, senza identificativi", {
  skip_if_not_installed("Matrix")
  em <- read_employer_matrix()
  nomi <- rownames(em)
  n <- length(nomi)
  expect_true(all(grepl("^D[0-9]{5} \u2013 ", nomi[-n])))
  # Il rango cresce lungo le righe
  rango <- as.integer(substr(nomi[-n], 2L, 6L))
  expect_false(is.unsorted(rango, strictly = TRUE))
  expect_true(all(rango >= 1L & rango <= 10000L))
  # Nessun codice di 11 cifre e nessun hash di 32 caratteri
  expect_false(any(grepl("[0-9]{11}|[0-9a-f]{32}", nomi)))
  expect_false(any(grepl("&[a-zA-Z]+;|&#[0-9]+;", nomi)))
  expect_null(attr(em, "lake_versione"))
})

# 5. moneca_fast2(): percorso sparso e denso -----

test_that("moneca_fast2() sparso e denso danno gli stessi segmenti", {
  skip_on_cran()
  skip_if_not_installed("Matrix")
  em <- read_employer_matrix()
  # Sottomatrice dei 500 nodi con più transizioni, con i margini ricalcolati
  n <- nrow(em)
  core <- em[-n, -n]
  tot <- Matrix::rowSums(core) + Matrix::colSums(core)
  keep <- sort(order(tot, decreasing = TRUE)[1:500])
  sub <- core[keep, keep]
  sub <- rbind(
    cbind(sub, Total = Matrix::rowSums(sub)),
    Total = c(Matrix::colSums(sub), sum(sub))
  )
  sub <- methods::as(methods::as(sub, "generalMatrix"), "CsparseMatrix")
  seg_sparse <- moneca_fast2(sub, segment.levels = 2)
  seg_dense <- moneca_fast2(as.matrix(sub), segment.levels = 2)
  expect_identical(seg_sparse$segment.list, seg_dense$segment.list)
})

test_that("moneca_fast2() segmenta la matrice completa sul percorso sparso", {
  skip_on_cran()
  skip_if_not_installed("Matrix")
  em <- read_employer_matrix()
  seg <- moneca_fast2(em, segment.levels = 2)
  expect_s3_class(seg, "moneca")
  expect_identical(length(seg$segment.list[[1]]), nrow(em) - 1L)
  expect_s4_class(seg$mat.list[[1]], "dgCMatrix")
})

# 6. Errori -----

test_that("moneca_fast2() rifiuta cut.off negativo sulla matrice sparsa", {
  skip_if_not_installed("Matrix")
  em <- read_employer_matrix()
  n <- nrow(em)
  sub <- em[c(1:50, n), c(1:50, n)]
  expect_error(moneca_fast2(sub, cut.off = -1), "cut.off < 0")
})
