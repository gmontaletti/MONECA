# Test della matrice reale distribuita in inst/extdata
#
# profession_matrix_lombardia.rds è prodotta da
# data-raw/profession_matrix_lombardia.R a partire dal dataset del data lake
# out_residence.profession_matrix_8day: 127 professioni (le tre delle forze
# armate sono escluse) più la riga e la colonna dei totali, "Total".

# 1. Helper -----

extdata_profession_path <- function() {
  system.file(
    "extdata",
    "profession_matrix_lombardia.rds",
    package = "moneca"
  )
}

# Decodifica delle entità HTML nelle etichette, come in
# data-raw/profession_matrix_lombardia.R; serve al confronto con il lake.
decodifica_entita_html <- function(x) {
  entita <- c(
    agrave = "\u00e0", egrave = "\u00e8", eacute = "\u00e9",
    igrave = "\u00ec", ograve = "\u00f2", ugrave = "\u00f9",
    Agrave = "\u00c0", Egrave = "\u00c8", Eacute = "\u00c9",
    Igrave = "\u00cc", Ograve = "\u00d2", Ugrave = "\u00d9",
    apos = "'", rsquo = "\u2019", lsquo = "\u2018", quot = "\"",
    nbsp = " ", amp = "&"
  )
  numeriche <- unique(unlist(regmatches(x, gregexpr("&#[0-9]+;", x))))
  for (e in numeriche) {
    x <- gsub(e, intToUtf8(as.integer(gsub("[&#;]", "", e))), x, fixed = TRUE)
  }
  for (nome in setdiff(names(entita), "amp")) {
    x <- gsub(paste0("&", nome, ";"), entita[[nome]], x, fixed = TRUE)
  }
  gsub("&amp;", "&", x, fixed = TRUE)
}

forze_armate <- c(
  "Ufficiali delle forze armate",
  "Sergenti, sovraintendenti e marescialli delle forze armate",
  "Truppa delle forze armate"
)

# 2. Presenza e struttura -----

test_that("il file della matrice reale è installato con il pacchetto", {
  path <- extdata_profession_path()
  expect_true(nzchar(path))
  expect_true(file.exists(path))
})

test_that("la matrice reale è quadrata, numerica, senza NA né negativi", {
  pm <- readRDS(extdata_profession_path())
  expect_true(is.matrix(pm))
  expect_true(is.numeric(pm))
  expect_identical(dim(pm), c(128L, 128L))
  expect_false(is.null(rownames(pm)))
  expect_identical(rownames(pm), colnames(pm))
  expect_identical(anyDuplicated(rownames(pm)), 0L)
  expect_false(anyNA(pm))
  expect_true(all(pm >= 0))
})

test_that("ultima riga e ultima colonna sono i totali del core", {
  pm <- readRDS(extdata_profession_path())
  n <- nrow(pm)
  core <- pm[-n, -n]
  expect_identical(rownames(pm)[n], "Total")
  # I conteggi sono memorizzati come interi: le somme di interi sono esatte e
  # non dipendono dalla piattaforma, quindi il confronto può essere esatto.
  # colSums()/rowSums() restituiscono double, da qui as.integer().
  expect_identical(typeof(pm), "integer")
  expect_identical(unname(pm[n, -n]), as.integer(colSums(core)))
  expect_identical(unname(pm[-n, n]), as.integer(rowSums(core)))
  expect_identical(pm[n, n], sum(core))
  expect_identical(pm[n, n], 7718721L)
})

test_that("nessuna etichetta contiene entità HTML", {
  pm <- readRDS(extdata_profession_path())
  expect_false(any(grepl("&[a-zA-Z]+;|&#[0-9]+;", rownames(pm))))
  expect_false(any(grepl("&[a-zA-Z]+;|&#[0-9]+;", colnames(pm))))
  expect_true(all(validUTF8(rownames(pm))))
})

test_that("nessuna professione delle forze armate è presente", {
  pm <- readRDS(extdata_profession_path())
  expect_false(any(forze_armate %in% rownames(pm)))
  expect_false(any(grepl("forze armate", rownames(pm), fixed = TRUE)))
})

# 3. Segmentazione con moneca_fast2() -----

test_that("moneca_fast2() con i default dà la segmentazione attesa", {
  skip_on_cran()
  pm <- readRDS(extdata_profession_path())
  seg <- moneca_fast2(pm)

  # Output discreti: confronto esatto.
  # lengths(segment.list): al livello 1 un elemento per professione; dal
  # livello 2 solo i segmenti con più di un membro.
  expect_identical(lengths(seg$segment.list), c(127L, 23L, 7L, 3L))
  # Unità di analisi per livello (righe di mat.list meno la riga dei
  # totali): segmenti più nodi non aggregati.
  expect_identical(
    vapply(seg$mat.list, nrow, integer(1)) - 1L,
    c(127L, 24L, 10L, 7L)
  )
})

# 4. Coerenza con il data lake -----

test_that("il file coincide con la matrice del lake senza forze armate", {
  skip_on_cran()
  skip_if(!lake_fixture_available(), lake_fixture_reason())

  pm <- readRDS(extdata_profession_path())
  mx <- load_lake_profession_matrix()
  attr(mx, "lake_versione") <- NULL
  # Il file ha le etichette decodificate: si applica la stessa decodifica
  etichette <- decodifica_entita_html(rownames(mx))
  dimnames(mx) <- list(etichette, etichette)

  keep <- !(rownames(mx) %in% forze_armate)
  expect_identical(sum(!keep), 3L)
  core <- mx[keep, keep]
  expected <- rbind(cbind(core, rowSums(core)), c(colSums(core), sum(core)))
  nomi <- c(rownames(core), "Total")
  dimnames(expected) <- list(nomi, nomi)

  # Il lake memorizza i conteggi come double senza parte frazionaria, il file
  # come interi: verificata l'interezza, il confronto è esatto.
  expect_true(all(expected == round(expected)))
  storage.mode(expected) <- "integer"
  expect_identical(pm, expected)
})
