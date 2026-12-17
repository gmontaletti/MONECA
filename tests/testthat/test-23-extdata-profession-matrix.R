# Test della matrice reale distribuita in inst/extdata
#
# profession_matrix_lombardia.rds è prodotta da
# data-raw/profession_matrix_lombardia.R a partire dal dataset del data lake
# out_residence.profession_matrix_8day: 127 professioni (le tre delle forze
# armate sono escluse) più la riga e la colonna dei totali, "Total".
#
# Lo stesso file verifica le altre due matrici reali, sezioni 5-7:
# sector_matrix_lombardia.rds (data-raw/sector_matrix_lombardia.R, 286 gruppi
# ATECO più "Total") e sector_profession_matrix_lombardia.rds
# (data-raw/sector_profession_matrix_lombardia.R, 7.967 nodi divisione ATECO x
# professione più "Total", dgCMatrix). I test leggono solo i file distribuiti
# e la tabella gruppo -> divisione in tests/testthat/fixtures, mai il lake.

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
    agrave = "\u00e0",
    egrave = "\u00e8",
    eacute = "\u00e9",
    igrave = "\u00ec",
    ograve = "\u00f2",
    ugrave = "\u00f9",
    Agrave = "\u00c0",
    Egrave = "\u00c8",
    Eacute = "\u00c9",
    Igrave = "\u00cc",
    Ograve = "\u00d2",
    Ugrave = "\u00d9",
    apos = "'",
    rsquo = "\u2019",
    lsquo = "\u2018",
    quot = "\"",
    nbsp = " ",
    amp = "&"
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

# 5. Matrice per gruppi ATECO -----

extdata_sector_path <- function() {
  system.file("extdata", "sector_matrix_lombardia.rds", package = "moneca")
}

extdata_sector_profession_path <- function() {
  system.file(
    "extdata",
    "sector_profession_matrix_lombardia.rds",
    package = "moneca"
  )
}

# Tabella gruppo ATECO -> divisione, scritta da
# data-raw/sector_matrix_lombardia.R a partire da ref.sl2_dom_ateco_gruppo e
# ref.ateco_2022: una riga per gruppo, nello stesso ordine della matrice.
sector_division_map <- function() {
  readRDS(test_path("fixtures", "sector_division_map.rds"))
}

# Separatore fra divisione e professione nelle etichette della congiunta
separatore_congiunta <- " \u2013 "

test_that("la matrice ATECO è installata, quadrata, intera, senza NA", {
  path <- extdata_sector_path()
  expect_true(nzchar(path))
  expect_true(file.exists(path))

  sm <- readRDS(path)
  expect_true(is.matrix(sm))
  expect_identical(typeof(sm), "integer")
  expect_identical(dim(sm), c(287L, 287L))
  expect_identical(rownames(sm), colnames(sm))
  expect_identical(anyDuplicated(rownames(sm)), 0L)
  expect_false(anyNA(sm))
  expect_true(all(sm >= 0L))
  expect_false(any(grepl("&[a-zA-Z]+;|&#[0-9]+;", rownames(sm))))
  expect_true(all(validUTF8(rownames(sm))))
})

test_that("la matrice ATECO ha i totali nell'ultima riga e colonna", {
  sm <- readRDS(extdata_sector_path())
  n <- nrow(sm)
  core <- sm[-n, -n]
  expect_identical(rownames(sm)[n], "Total")
  expect_identical(unname(sm[n, -n]), as.integer(colSums(core)))
  expect_identical(unname(sm[-n, n]), as.integer(rowSums(core)))
  expect_identical(sm[n, n], sum(core))
  expect_identical(sm[n, n], 7718812L)
})

# 6. Matrice congiunta divisione ATECO x professione -----

test_that("la matrice congiunta è una dgCMatrix con conteggi interi", {
  skip_if_not_installed("Matrix")
  path <- extdata_sector_profession_path()
  expect_true(nzchar(path))
  expect_true(file.exists(path))

  spm <- readRDS(path)
  expect_s4_class(spm, "dgCMatrix")
  expect_identical(dim(spm), c(7968L, 7968L))
  expect_identical(rownames(spm), colnames(spm))
  expect_identical(anyDuplicated(rownames(spm)), 0L)
  # Matrix non ha una classe sparsa intera: i valori sono double senza
  # parte frazionaria.
  expect_false(anyNA(spm@x))
  expect_true(all(spm@x >= 0))
  expect_true(all(spm@x == round(spm@x)))
  expect_false(any(grepl("&[a-zA-Z]+;|&#[0-9]+;", rownames(spm))))
  expect_true(all(validUTF8(rownames(spm))))
})

test_that("la matrice congiunta ha i totali nell'ultima riga e colonna", {
  skip_if_not_installed("Matrix")
  spm <- readRDS(extdata_sector_profession_path())
  n <- nrow(spm)
  core <- spm[-n, -n]
  expect_identical(rownames(spm)[n], "Total")
  # Somme di interi in double, sotto 2^53: esatte su ogni piattaforma.
  expect_identical(unname(spm[n, -n]), unname(Matrix::colSums(core)))
  expect_identical(unname(spm[-n, n]), unname(Matrix::rowSums(core)))
  expect_identical(spm[n, n], sum(core))
  expect_identical(spm[n, n], 7718721)
  # Nessun nodo senza transizioni sia in uscita sia in entrata
  expect_false(any(Matrix::rowSums(core) == 0 & Matrix::colSums(core) == 0))
})

test_that("le etichette della congiunta sono divisione e professione", {
  skip_if_not_installed("Matrix")
  spm <- readRDS(extdata_sector_profession_path())
  n <- nrow(spm)
  parti <- strsplit(rownames(spm)[-n], separatore_congiunta, fixed = TRUE)
  expect_true(all(lengths(parti) == 2L))
  professione <- vapply(parti, `[`, character(1), 2L)
  expect_false(any(forze_armate %in% professione))
  expect_false(any(grepl("forze armate", rownames(spm), fixed = TRUE)))
})

# 7. Coerenza fra i tre file -----

# Le tre matrici vengono dalle stesse transizioni. La congiunta e quella per
# professione escludono le transizioni con origine o destinazione nelle forze
# armate; la matrice ATECO no. Nella versione distribuita sono 91 transizioni:
# 46 dalle forze armate verso altre professioni, 37 nella direzione opposta e
# 8 fra professioni delle forze armate. Nessun'altra transizione manca: la
# congiunta esclude anche i codici mancanti, ma nei dati non ce ne sono.

test_that("i margini della congiunta per professione coincidono", {
  skip_if_not_installed("Matrix")
  spm <- readRDS(extdata_sector_profession_path())
  pm <- readRDS(extdata_profession_path())
  n <- nrow(spm)
  k <- nrow(pm)
  professione <- sub(
    paste0("^.*", separatore_congiunta),
    "",
    rownames(spm)[-n]
  )
  expect_setequal(unique(professione), rownames(pm)[-k])

  righe <- tapply(as.numeric(spm[-n, n]), professione, sum)
  colonne <- tapply(as.numeric(spm[n, -n]), professione, sum)
  # Stesso insieme di transizioni: differenza nulla, confronto esatto.
  expect_identical(
    as.integer(righe[rownames(pm)[-k]]),
    unname(pm[-k, k])
  )
  expect_identical(
    as.integer(colonne[rownames(pm)[-k]]),
    unname(pm[k, -k])
  )
})

test_that("i margini per divisione differiscono solo per le forze armate", {
  skip_if_not_installed("Matrix")
  spm <- readRDS(extdata_sector_profession_path())
  sm <- readRDS(extdata_sector_path())
  map <- sector_division_map()
  n <- nrow(spm)
  s <- nrow(sm)
  expect_identical(map$gruppo, rownames(sm)[-s])
  expect_false(anyNA(map$divisione))

  divisione <- sub(
    paste0(separatore_congiunta, ".*$"),
    "",
    rownames(spm)[-n]
  )
  expect_setequal(unique(divisione), unique(map$divisione))
  livelli <- sort(unique(divisione))

  aggrega <- function(x, gruppo) {
    as.integer(tapply(as.numeric(x), factor(gruppo, levels = livelli), sum))
  }
  diff_righe <- aggrega(sm[-s, s], map$divisione) -
    aggrega(spm[-n, n], divisione)
  diff_colonne <- aggrega(sm[s, -s], map$divisione) -
    aggrega(spm[n, -n], divisione)

  # La matrice ATECO contiene la congiunta: nessuna divisione ha meno
  # transizioni, e la differenza totale è di 91 transizioni, sia in uscita
  # sia in entrata.
  expect_true(all(diff_righe >= 0L))
  expect_true(all(diff_colonne >= 0L))
  expect_identical(sum(diff_righe), 91L)
  expect_identical(sum(diff_colonne), 91L)
  expect_identical(sm[s, s] - as.integer(spm[n, n]), 91L)
  pm <- readRDS(extdata_profession_path())
  expect_identical(pm[nrow(pm), ncol(pm)], as.integer(spm[n, n]))
})
