# data-raw/sector_profession_matrix_lombardia.R
#
# Prepara inst/extdata/sector_profession_matrix_lombardia.rds, la matrice
# reale di mobilità congiunta settore x professione distribuita con il
# pacchetto, in formato sparso (Matrix::dgCMatrix).
#
# Fonte
#   Data lake, dataset out_residence.sector_profession_matrix_8day (oggetto R
#   pubblicato da data_pipeline, progetto residence_lake; snapshot 487 del
#   2026-12-10 07:26:57, versione
#   sha256:67b0c826ddee360bbb122bd05846cd83b1ab78f63e2e350898fb5b17ff2d10e0).
#   Il dataset è aggregato e si legge senza dati_personali.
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
#     consolidate_short_gaps(), max_gap_days = 8). Prima dell'accorpamento la
#     qualifica è ricodificata alla moda entro lo stesso datore (copertura
#     >= 0,7) e le oscillazioni brevi A -> B -> A entro 90 giorni sono
#     ricondotte ad A (_targets_residence.R:224-269; R/label_mobility.R).
#   - Transizione: coppia di episodi di lavoro consecutivi della stessa
#     persona; settore e professione di origine sono quelli dell'episodio che
#     termina, settore e professione di destinazione quelli dell'episodio
#     successivo (R/transitions.R:160-246). L'unità è la transizione, non la
#     persona.
#   - "8day": si tengono solo le transizioni in cui tra la fine dell'episodio
#     di origine e l'inizio di quello di destinazione passano più di 8 giorni
#     (_targets_residence.R:644-650, target transitions_8day).
#   - Nodo: coppia (divisione ATECO a 2 cifre, professione ISTAT a 3 cifre).
#     create_sector_profession_transition_matrix() (R/transitions.R:639-720;
#     target sector_profession_matrix_raw_8day, _targets_residence.R:712-720,
#     con sector_level = "2digit" e drop_profession_majors = "9"):
#       * tiene le transizioni chiuse senza codici mancanti nei quattro campi
#         (settore e professione di origine e di destinazione);
#       * esclude le transizioni con origine o destinazione in una professione
#         del grande gruppo 9 (forze armate);
#       * tronca il gruppo ATECO (3 cifre, campo COB ATECO_GRUPPO) alla
#         divisione (prime due cifre) e conta le transizioni per coppia di
#         nodi.
#   - Etichette: "<nome della divisione> – <nome della professione>", con il
#     trattino lungo U+2013; nomi delle divisioni da ref.ateco_2022, nomi
#     delle professioni dal dominio delle qualifiche
#     (enrich_sector_profession_edges(), R/transition_enrichment.R:641-720;
#     target sector_profession_matrix_raw_labeled_8day,
#     _targets_residence.R:722-730).
#   - Matrice: convert_transitions_to_matrix(sparse = TRUE)
#     (R/transition_enrichment.R:476-500; target sector_profession_matrix_8day,
#     _targets_residence.R:732-739). I nodi sono solo le coppie osservate
#     almeno una volta come origine o come destinazione: delle 87 x 127
#     coppie possibili ne compaiono 7.967. Righe = nodo di origine,
#     colonne = nodo di destinazione.
#   Il totale (7.718.721) coincide con quello della matrice per professione
#   del pacchetto, che esclude le stesse forze armate, ed è di 91 inferiore a
#   quello della matrice per gruppi ATECO (7.718.812), che non le esclude.
#
# Trasformazioni applicate qui
#   0. si decodificano le entità HTML presenti nelle etichette (nella versione
#      letta: "&agrave;" in "nell'universit&agrave;", in 69 nodi);
#   1. si tolgono i nodi con totale nullo sia in riga sia in colonna (nella
#      versione letta: nessuno, perché la pipeline crea solo i nodi
#      osservati). Non si applica nessuna soglia minima;
#   2. si aggiungono la riga e la colonna dei totali, etichettate "Total"
#      come i margini che moneca_fast() aggiunge da sé (R/moneca_fast.R).
#   La matrice resta una dgCMatrix: il pacchetto Matrix non ha una classe
#   sparsa a valori interi, quindi i conteggi sono double senza parte
#   frazionaria (verificato sotto). Con la riga e la colonna dei totali la
#   matrice ha 7.968 x 7.968 celle, di cui l'1,2% non nulle.
#
# Data di estrazione: 2026-12-17.
#
# Esecuzione: dalla radice del pacchetto, con DATALAKE_DIR impostata,
#   Rscript data-raw/sector_profession_matrix_lombardia.R

# 1. Disponibilità del data lake -----

lake_id <- "out_residence.sector_profession_matrix_8day"
output_path <- file.path(
  "inst",
  "extdata",
  "sector_profession_matrix_lombardia.rds"
)

lake_dir <- Sys.getenv("DATALAKE_DIR")
if (!requireNamespace("dlake", quietly = TRUE)) {
  stop("Data lake non raggiungibile: il pacchetto 'dlake' non è installato.")
}
if (!requireNamespace("Matrix", quietly = TRUE)) {
  stop("Il pacchetto 'Matrix' non è installato.")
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
  inherits(mx, "dgCMatrix"),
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

n_entita <- sum(grepl("&[a-zA-Z]+;|&#[0-9]+;", rownames(mx)))
etichette <- decodifica_entita_html(rownames(mx))
stopifnot(
  !any(grepl("&[a-zA-Z]+;|&#[0-9]+;", etichette)),
  !anyDuplicated(etichette)
)
dimnames(mx) <- list(etichette, etichette)

# 2.2 Struttura delle etichette e assenza delle forze armate -----

# Ogni etichetta ha esattamente un separatore " – " fra divisione e
# professione: i test ricavano le due parti da qui.
separatore <- " \u2013 "
parti <- strsplit(etichette, separatore, fixed = TRUE)
stopifnot(all(lengths(parti) == 2L))

forze_armate <- c(
  "Ufficiali delle forze armate",
  "Sergenti, sovraintendenti e marescialli delle forze armate",
  "Truppa delle forze armate"
)
professione <- vapply(parti, `[`, character(1), 2L)
if (
  any(professione %in% forze_armate) ||
    any(grepl("forze armate", etichette, fixed = TRUE))
) {
  stop("La matrice letta contiene professioni delle forze armate.")
}

# 3. Assenza di margini nella matrice letta -----

if (any(c("Total", "Totale") %in% etichette)) {
  stop("La matrice letta contiene già una riga o una colonna dei totali.")
}
n_mx <- nrow(mx)
gia_totali <- isTRUE(all.equal(
  unname(Matrix::colSums(mx[-n_mx, -n_mx])),
  unname(as.numeric(mx[n_mx, -n_mx]))
)) &&
  isTRUE(all.equal(
    unname(Matrix::rowSums(mx[-n_mx, -n_mx])),
    unname(as.numeric(mx[-n_mx, n_mx]))
  ))
if (gia_totali) {
  stop("La matrice letta contiene già una riga o una colonna dei totali.")
}

# 4. Rimozione dei nodi senza transizioni -----

# Si tolgono solo i nodi con totale nullo sia in riga sia in colonna; un nodo
# solo di origine o solo di destinazione resta.
vuoti <- Matrix::rowSums(mx) == 0 & Matrix::colSums(mx) == 0
n_rimossi <- sum(vuoti)
core <- mx[!vuoti, !vuoti, drop = FALSE]

# 5. Aggiunta dei totali -----

# I conteggi devono essere interi; restano double perché Matrix non ha una
# classe sparsa intera. cbind()/rbind() di Matrix mantengono la dgCMatrix.
stopifnot(
  all(core@x == round(core@x)),
  all(core@x > 0),
  sum(core) < .Machine$integer.max
)
nomi <- c(rownames(core), "Total")
righe <- Matrix::rowSums(core)
colonne <- Matrix::colSums(core)
sector_profession_matrix_lombardia <- rbind(
  cbind(core, Total = righe),
  Total = c(colonne, sum(core))
)
sector_profession_matrix_lombardia <- methods::as(
  sector_profession_matrix_lombardia,
  "generalMatrix"
)
sector_profession_matrix_lombardia <- methods::as(
  sector_profession_matrix_lombardia,
  "CsparseMatrix"
)
dimnames(sector_profession_matrix_lombardia) <- list(nomi, nomi)

# 6. Controlli -----

spm <- sector_profession_matrix_lombardia
n <- nrow(spm)
core_out <- spm[-n, -n]
stopifnot(
  inherits(spm, "dgCMatrix"),
  identical(dim(spm), c(7968L, 7968L)),
  is.double(spm@x),
  !anyNA(spm@x),
  all(spm@x >= 0),
  all(spm@x == round(spm@x)),
  identical(rownames(spm), colnames(spm)),
  !anyDuplicated(rownames(spm)),
  identical(rownames(spm)[n], "Total"),
  !any(grepl("&[a-zA-Z]+;|&#[0-9]+;", nomi)),
  !any(grepl("forze armate", nomi, fixed = TRUE)),
  identical(unname(spm[n, -n]), unname(Matrix::colSums(core_out))),
  identical(unname(spm[-n, n]), unname(Matrix::rowSums(core_out))),
  spm[n, n] == sum(core_out),
  sum(core_out) == sum(mx),
  spm[n, n] == 7718721
)

message(sprintf(
  paste0(
    "Matrice %d x %d (dgCMatrix, %s celle non nulle, %.2f%%); ",
    "transizioni %s; diagonale %.1f%%; nodi rimossi %d; ",
    "etichette con entità HTML decodificate %d."
  ),
  n,
  n,
  format(Matrix::nnzero(spm), big.mark = ".", decimal.mark = ","),
  100 * Matrix::nnzero(spm) / (as.numeric(n) * n),
  format(spm[n, n], big.mark = ".", decimal.mark = ",", scientific = FALSE),
  100 * sum(Matrix::diag(core_out)) / spm[n, n],
  n_rimossi,
  n_entita
))

# 7. Salvataggio -----

dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(sector_profession_matrix_lombardia, output_path, compress = "xz")
message(sprintf(
  "Salvato %s (%.1f kB).",
  output_path,
  file.size(output_path) / 1024
))
