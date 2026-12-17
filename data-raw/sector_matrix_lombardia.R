# data-raw/sector_matrix_lombardia.R
#
# Prepara inst/extdata/sector_matrix_lombardia.rds, la matrice reale di
# mobilità tra gruppi ATECO (3 cifre) distribuita con il pacchetto, e la
# tabella di corrispondenza gruppo -> divisione usata dai test
# (tests/testthat/fixtures/sector_division_map.rds).
#
# Fonte
#   Data lake, dataset out_residence.sector_matrix_8day (oggetto R pubblicato
#   da data_pipeline, progetto residence_lake; snapshot 487 del
#   2026-12-10 07:26:57, versione
#   sha256:bf696b3e96404557f25351cbbf4ba05c0f2a042107829b95bb5e5abff0faf88f).
#   Il dataset è aggregato e si legge senza dati_personali.
#   Per la tabella gruppo -> divisione: ref.sl2_dom_ateco_gruppo (codici e
#   nomi dei gruppi) e ref.ateco_2022 (nomi delle divisioni), stesso snapshot.
#
# Definizione (dal codice di data_pipeline, riferimenti a file e righe)
#   Dati di partenza, perimetro, periodo, episodi e transizioni sono gli
#   stessi della matrice per professione (data-raw/profession_matrix_lombardia.R):
#   - Dati di partenza: comunicazioni obbligatorie (COB), vista del lake
#     cob.rapporti_pipeline, troncata alla data di stabilizzazione
#     2026-06-30 (R/lake_functions.R:40-52, 80-130).
#   - Perimetro territoriale: rapporti di lavoro di lavoratori con comune di
#     residenza (COMUNE_LAVORATORE) in Lombardia, qualunque sia la sede di
#     lavoro (_targets_residence.R:166-185).
#   - Periodo: rapporti con data di fine >= 2016-06-30, cioè dieci anni prima
#     della data di stabilizzazione (_targets_residence.R:109-119;
#     R/data_loading.R:179-211).
#   - Episodi di lavoro: i rapporti sono ridotti a episodi non sovrapposti
#     con vecshift, poi accorpati per stesso datore (pause <= 8 giorni) e per
#     pause brevi indipendentemente dal datore (<= 8 giorni), con gli attributi
#     del primo rapporto dell'episodio (_targets_residence.R:187-291;
#     R/data_loading.R:346-432; longworkR consolidate_by_employer() e
#     consolidate_short_gaps(), max_gap_days = 8).
#   - Transizione: coppia di episodi di lavoro consecutivi della stessa
#     persona; il settore di origine è quello dell'episodio che termina, il
#     settore di destinazione quello dell'episodio successivo
#     (R/transitions.R:160-246). L'unità è la transizione, non la persona.
#   - "8day": si tengono solo le transizioni in cui tra la fine dell'episodio
#     di origine e l'inizio di quello di destinazione passano più di 8 giorni
#     (_targets_residence.R:644-650, target transitions_8day).
#   - Settori: gruppo ATECO a 3 cifre del campo COB ATECO_GRUPPO
#     (R/data_preparation.R:943), etichette dal dominio
#     ref.sl2_dom_ateco_gruppo (R/lake_functions.R:398-400). I 32 gruppi
#     assenti dal dominio restano etichettati con il codice (per esempio
#     "41.0", "62.1"): non si trovano neppure in ref.ateco_2022, e qui non
#     si rietichettano.
#   - Matrice: conteggi delle transizioni chiuse per coppia (origine,
#     destinazione) di gruppi (create_transition_matrices(),
#     R/transitions.R:530-576; target transition_matrices_8day e
#     sector_matrix_raw_8day, _targets_residence.R:652-670), arricchiti con le
#     etichette e convertiti in matrice quadrata densa (target
#     sector_matrix_8day, _targets_residence.R:703-707;
#     R/transition_enrichment.R:476-520). Righe = gruppo di origine,
#     colonne = gruppo di destinazione.
#   A differenza della matrice per professione e di quella congiunta
#   settore x professione, qui non c'è il filtro sulle forze armate: il totale
#   (7.718.812) supera di 91 quello delle altre due matrici del pacchetto
#   (7.718.721). Le 91 transizioni sono quelle con origine o destinazione in
#   una professione delle forze armate.
#
# Trasformazioni applicate qui
#   0. si decodificano le entità HTML eventualmente presenti nelle etichette
#      (nella versione letta non ce ne sono);
#   1. si verifica che la matrice letta non contenga già i margini;
#   2. si aggiungono la riga e la colonna dei totali, etichettate "Total"
#      come i margini che moneca_fast() aggiunge da sé (R/moneca_fast.R).
#   Nessun gruppo è escluso.
#
# Data di estrazione: 2026-12-17.
#
# Esecuzione: dalla radice del pacchetto, con DATALAKE_DIR impostata,
#   Rscript data-raw/sector_matrix_lombardia.R

# 1. Disponibilità del data lake -----

lake_id <- "out_residence.sector_matrix_8day"
output_path <- file.path("inst", "extdata", "sector_matrix_lombardia.rds")
map_path <- file.path(
  "tests",
  "testthat",
  "fixtures",
  "sector_division_map.rds"
)

lake_dir <- Sys.getenv("DATALAKE_DIR")
if (!requireNamespace("dlake", quietly = TRUE)) {
  stop("Data lake non raggiungibile: il pacchetto 'dlake' non è installato.")
}
if (!nzchar(lake_dir)) {
  stop("Data lake non raggiungibile: DATALAKE_DIR non è impostata.")
}
if (!dir.exists(lake_dir)) {
  stop(sprintf(
    "Data lake non raggiungibile: DATALAKE_DIR punta a '%s', che non esiste.",
    lake_dir
  ))
}
if (
  !file.exists("DESCRIPTION") ||
    !identical(unname(read.dcf("DESCRIPTION")[, "Package"]), "moneca")
) {
  stop("Eseguire lo script dalla radice del pacchetto moneca.")
}

# 2. Lettura -----

mx <- dlake::lake_get(lake_id)
versione <- attr(mx, "lake_versione")
message(sprintf(
  "Lake: %s, snapshot %d (%s), sha256 %s.",
  versione$dataset,
  versione$snapshot_id,
  format(versione$snapshot_time),
  versione$sha256
))
attr(mx, "lake_versione") <- NULL

stopifnot(
  is.matrix(mx),
  is.numeric(mx),
  nrow(mx) == ncol(mx),
  identical(rownames(mx), colnames(mx))
)

# 2.1 Decodifica delle entità HTML nelle etichette -----

# Stessa funzione di data-raw/profession_matrix_lombardia.R: le entità con
# nome tramite una tabella, quelle numeriche (&#NNN;) con intToUtf8().
# Un'entità con nome assente dalla tabella ferma lo script.
decodifica_entita_html <- function(x) {
  entita <- c(
    agrave = "à",
    egrave = "è",
    eacute = "é",
    igrave = "ì",
    ograve = "ò",
    ugrave = "ù",
    Agrave = "À",
    Egrave = "È",
    Eacute = "É",
    Igrave = "Ì",
    Ograve = "Ò",
    Ugrave = "Ù",
    apos = "'",
    rsquo = "’",
    lsquo = "‘",
    quot = "\"",
    nbsp = " ",
    amp = "&"
  )
  numeriche <- unique(unlist(regmatches(x, gregexpr("&#[0-9]+;", x))))
  for (e in numeriche) {
    codice <- as.integer(gsub("[&#;]", "", e))
    x <- gsub(e, intToUtf8(codice), x, fixed = TRUE)
  }
  con_nome <- unique(unlist(regmatches(x, gregexpr("&[a-zA-Z]+;", x))))
  sconosciute <- setdiff(gsub("[&;]", "", con_nome), names(entita))
  if (length(sconosciute) > 0) {
    stop(
      "Entità HTML non gestite nelle etichette: ",
      paste0("&", sconosciute, ";", collapse = ", ")
    )
  }
  for (nome in setdiff(names(entita), "amp")) {
    x <- gsub(paste0("&", nome, ";"), entita[[nome]], x, fixed = TRUE)
  }
  gsub("&amp;", "&", x, fixed = TRUE)
}

etichette <- decodifica_entita_html(rownames(mx))
stopifnot(
  !any(grepl("&[a-zA-Z]+;|&#[0-9]+;", etichette)),
  !anyDuplicated(etichette)
)
dimnames(mx) <- list(etichette, etichette)

# 3. Assenza di margini nella matrice letta -----

n_mx <- nrow(mx)
gia_totali <- isTRUE(all.equal(
  unname(mx[n_mx, -n_mx]),
  unname(colSums(mx[-n_mx, -n_mx]))
)) &&
  isTRUE(all.equal(
    unname(mx[-n_mx, n_mx]),
    unname(rowSums(mx[-n_mx, -n_mx]))
  ))
if (gia_totali || any(c("Total", "Totale") %in% rownames(mx))) {
  stop("La matrice letta contiene già una riga o una colonna dei totali.")
}

# 4. Aggiunta dei totali -----

# I conteggi sono interi memorizzati come double: si convertono a intero
# dopo aver verificato che non ci siano parti frazionarie.
core <- mx
stopifnot(all(core == round(core)), sum(core) < .Machine$integer.max)
storage.mode(core) <- "integer"
nomi <- c(rownames(core), "Total")
sector_matrix_lombardia <- rbind(
  cbind(core, rowSums(core)),
  c(colSums(core), sum(core))
)
storage.mode(sector_matrix_lombardia) <- "integer"
dimnames(sector_matrix_lombardia) <- list(nomi, nomi)

# 5. Controlli -----

sm <- sector_matrix_lombardia
n <- nrow(sm)
stopifnot(
  identical(dim(sm), c(287L, 287L)),
  is.integer(sm),
  !anyNA(sm),
  all(sm >= 0L),
  identical(rownames(sm), colnames(sm)),
  !anyDuplicated(rownames(sm)),
  !any(grepl("&[a-zA-Z]+;|&#[0-9]+;", nomi)),
  identical(unname(sm[n, -n]), as.integer(colSums(sm[-n, -n]))),
  identical(unname(sm[-n, n]), as.integer(rowSums(sm[-n, -n]))),
  identical(sm[n, n], sum(sm[-n, -n])),
  sm[n, n] == sum(mx),
  identical(sm[n, n], 7718812L)
)

message(sprintf(
  "Matrice %d x %d; transizioni %s; diagonale %.1f%%.",
  n,
  n,
  format(sm[n, n], big.mark = ".", decimal.mark = ","),
  100 * sum(diag(sm[-n, -n])) / sm[n, n]
))

# 6. Tabella gruppo -> divisione per i test -----

# La matrice congiunta settore x professione è alla divisione ATECO (2 cifre)
# ed è etichettata con i nomi di ref.ateco_2022; questa matrice è al gruppo
# (3 cifre) ed è etichettata con i nomi di ref.sl2_dom_ateco_gruppo, oppure
# con il codice del gruppo quando il nome manca. Il codice del gruppo si
# ricava dal nome tramite il dominio, la divisione dalle sue prime due cifre
# (come substr(from_sector, 1, 2) in R/transitions.R:683-684).
gruppi <- as.data.frame(dlake::lake_get("ref.sl2_dom_ateco_gruppo"))
ateco <- as.data.frame(dlake::lake_get("ref.ateco_2022"))
names(ateco) <- c("ateco", "nome")
divisioni <- ateco[nchar(ateco$ateco) == 2, ]
stopifnot(
  !anyDuplicated(gruppi$DES_GRUPPO),
  !anyDuplicated(divisioni$ateco)
)

gruppo <- rownames(core)
e_codice <- grepl("^[0-9]{2}\\.[0-9]$", gruppo)
cod_gruppo <- gruppo
cod_gruppo[!e_codice] <- gruppi$COD_GRUPPO[match(
  gruppo[!e_codice],
  decodifica_entita_html(gruppi$DES_GRUPPO)
)]
cod_divisione <- substr(cod_gruppo, 1, 2)
sector_division_map <- data.frame(
  gruppo = gruppo,
  cod_gruppo = cod_gruppo,
  cod_divisione = cod_divisione,
  divisione = decodifica_entita_html(
    divisioni$nome[match(cod_divisione, divisioni$ateco)]
  ),
  stringsAsFactors = FALSE
)
stopifnot(
  !anyNA(sector_division_map),
  identical(sector_division_map$gruppo, rownames(core))
)
message(sprintf(
  "Gruppi: %d (%d etichettati con il codice); divisioni: %d.",
  nrow(sector_division_map),
  sum(e_codice),
  length(unique(sector_division_map$cod_divisione))
))

# 7. Salvataggio -----

dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(sector_matrix_lombardia, output_path, compress = "xz")
message(sprintf(
  "Salvato %s (%.1f kB).",
  output_path,
  file.size(output_path) / 1024
))

dir.create(dirname(map_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(sector_division_map, map_path, compress = "xz")
message(sprintf(
  "Salvato %s (%.1f kB).",
  map_path,
  file.size(map_path) / 1024
))
