# data-raw/profession_matrix_lombardia.R
#
# Prepara inst/extdata/profession_matrix_lombardia.rds, la matrice reale di
# mobilità tra professioni distribuita con il pacchetto.
#
# Fonte
#   Data lake, dataset out_residence.profession_matrix_8day (oggetto R
#   pubblicato da data_pipeline, progetto residence_lake; versione
#   sha256:6988d06268ac91731c6895a1a70d26d45bfe167509316368733e1025fc3136e1,
#   pubblicata il 2026-09-24). Il dataset è aggregato e si legge senza
#   dati_personali.
#
# Definizione (dal codice di data_pipeline, riferimenti a file e righe)
#   - Dati di partenza: comunicazioni obbligatorie (COB), vista del lake
#     cob.rapporti_pipeline, troncata alla data di stabilizzazione
#     2026-06-30 (R/lake_functions.R:40-52, 80-130).
#   - Perimetro territoriale: rapporti di lavoro di lavoratori con comune di
#     residenza (COMUNE_LAVORATORE) in Lombardia, qualunque sia la sede di
#     lavoro (_targets_residence.R:166-185).
#   - Periodo: rapporti con data di fine >= 2016-06-30, cioè dieci anni prima
#     della data di stabilizzazione (_targets_residence.R:109-119;
#     R/data_loading.R:179-211). Le date di transizione osservate vanno dal
#     2016-06-30 al 2026-06-20.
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
#     persona; la professione di origine è quella dell'episodio che termina,
#     la professione di destinazione quella dell'episodio successivo
#     (R/transitions.R:160-246). L'unità è la transizione, non la persona:
#     una persona contribuisce con tutte le sue transizioni (7.718.812
#     transizioni di 2.545.135 persone).
#   - "8day": si tengono solo le transizioni in cui tra la fine dell'episodio
#     di origine e l'inizio di quello di destinazione passano più di 8 giorni
#     (next_inizio - fine > 8; _targets_residence.R:644-650). Sono escluse le
#     transizioni con intervallo <= 8 giorni, comprese quelle tra episodi
#     sovrapposti (intervallo negativo).
#   - Professioni: codice ISTAT a 3 cifre del campo COB
#     COD_QUALIFICA_PROF_ISTAT_3DGT (R/data_preparation.R:843-960), etichette
#     dal dominio ref.sl2_dom_qualifica_cp2021 (R/lake_functions.R:352-367).
#     Il codice non dichiara se i codici a 3 cifre seguano la CP2011 o la
#     CP2021.
#   - Matrice: conteggi delle transizioni chiuse per coppia (origine,
#     destinazione) (R/transitions.R:530-576), convertiti in matrice quadrata
#     con le etichette come dimnames (R/transition_enrichment.R:476-520).
#     Righe = professione di origine, colonne = professione di destinazione.
#
# Trasformazioni applicate qui
#   0. si decodificano le entità HTML presenti nelle etichette (per esempio
#      "&agrave;" -> "à");
#   1. si tolgono le tre professioni delle forze armate (grande gruppo 9),
#      selezionate per nome;
#   2. si aggiungono la riga e la colonna dei totali, etichettate "Total"
#      come i margini che moneca_fast() aggiunge da sé (R/moneca_fast.R).
#   I totali sono ricalcolati sulla matrice ridotta: le transizioni da e
#   verso le forze armate non entrano nei margini.
#
# Data di estrazione: 2026-12-16.
#
# Esecuzione: dalla radice del pacchetto, con DATALAKE_DIR impostata,
#   Rscript data-raw/profession_matrix_lombardia.R

# 1. Disponibilità del data lake -----

lake_id <- "out_residence.profession_matrix_8day"
output_path <- file.path("inst", "extdata", "profession_matrix_lombardia.rds")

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
attr(mx, "lake_versione") <- NULL

stopifnot(
  is.matrix(mx),
  is.numeric(mx),
  nrow(mx) == ncol(mx),
  identical(rownames(mx), colnames(mx))
)

# 2.1 Decodifica delle entità HTML nelle etichette -----

# Alcune etichette del dominio delle qualifiche contengono entità HTML (nella
# versione letta: "&agrave;" in "nell'universit&agrave;"). Si decodificano con
# base R: le entità con nome tramite una tabella, quelle numeriche (&#NNN;)
# con intToUtf8(). Un'entità con nome assente dalla tabella ferma lo script.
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
  # Entità numeriche decimali
  numeriche <- unique(unlist(regmatches(x, gregexpr("&#[0-9]+;", x))))
  for (e in numeriche) {
    codice <- as.integer(gsub("[&#;]", "", e))
    x <- gsub(e, intToUtf8(codice), x, fixed = TRUE)
  }
  # Entità con nome; &amp; per ultima, per non creare nuove entità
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

# 3. Rimozione delle forze armate -----

forze_armate <- c(
  "Ufficiali delle forze armate",
  "Sergenti, sovraintendenti e marescialli delle forze armate",
  "Truppa delle forze armate"
)
mancanti <- setdiff(forze_armate, rownames(mx))
if (length(mancanti) > 0) {
  stop(
    "Professioni delle forze armate assenti dalla matrice: ",
    paste(mancanti, collapse = "; ")
  )
}

keep <- !(rownames(mx) %in% forze_armate)
core <- mx[keep, keep]

# 4. Assenza di margini nella matrice letta -----

n_core <- nrow(core)
gia_totali <- isTRUE(all.equal(
  unname(core[n_core, -n_core]),
  unname(colSums(core[-n_core, -n_core]))
)) &&
  isTRUE(all.equal(
    unname(core[-n_core, n_core]),
    unname(rowSums(core[-n_core, -n_core]))
  ))
if (gia_totali || any(c("Total", "Totale") %in% rownames(core))) {
  stop("La matrice letta contiene già una riga o una colonna dei totali.")
}

# 5. Aggiunta dei totali -----

# I conteggi sono interi memorizzati come double: si convertono a intero
# dopo aver verificato che non ci siano parti frazionarie.
stopifnot(all(core == round(core)), sum(core) < .Machine$integer.max)
storage.mode(core) <- "integer"
nomi <- c(rownames(core), "Total")
profession_matrix_lombardia <- rbind(
  cbind(core, rowSums(core)),
  c(colSums(core), sum(core))
)
storage.mode(profession_matrix_lombardia) <- "integer"
dimnames(profession_matrix_lombardia) <- list(nomi, nomi)

# 6. Controlli -----

pm <- profession_matrix_lombardia
n <- nrow(pm)
stopifnot(
  identical(dim(pm), c(128L, 128L)),
  is.integer(pm),
  !anyNA(pm),
  all(pm >= 0L),
  identical(rownames(pm), colnames(pm)),
  !any(grepl("&[a-zA-Z]+;|&#[0-9]+;", nomi)),
  !any(forze_armate %in% rownames(pm)),
  identical(unname(pm[n, -n]), as.integer(colSums(pm[-n, -n]))),
  identical(unname(pm[-n, n]), as.integer(rowSums(pm[-n, -n]))),
  identical(pm[n, n], sum(pm[-n, -n])),
  pm[n, n] == sum(mx[keep, keep])
)

message(sprintf(
  "Matrice %d x %d; transizioni %s (su %s nel lake); diagonale %.1f%%.",
  n,
  n,
  format(pm[n, n], big.mark = ".", decimal.mark = ","),
  format(sum(mx), big.mark = ".", decimal.mark = ","),
  100 * sum(diag(pm[-n, -n])) / pm[n, n]
))

# 7. Salvataggio -----

dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(profession_matrix_lombardia, output_path, compress = "xz")
message(sprintf(
  "Salvato %s (%.1f kB).",
  output_path,
  file.size(output_path) / 1024
))
