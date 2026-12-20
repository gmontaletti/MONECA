# data-raw/employer_matrix_lombardia.R
#
# Prepara inst/extdata/employer_matrix_lombardia.rds, la matrice reale di
# mobilità fra i 10.000 datori di lavoro con più avviamenti di residenti in
# Lombardia, in formato sparso (Matrix::dgCMatrix) e senza identificativi.
#
# Fonti
#   - Classifica dei datori: data lake, vista cob.rapporti_pipeline
#     (comunicazioni obbligatorie, troncata alla data di stabilizzazione
#     2026-06-30), aggregata dentro DuckDB con dlake::lake_query(); perimetro
#     dal dominio territoriale ref.sl2_dom_territoriale. Nel lake il datore è
#     già pseudonimizzato all'ingresso (dlake::lake_datore_sql(): codici di 11
#     cifre in chiaro, altri valori sostituiti da un hash di 32 caratteri).
#   - Episodi di lavoro con il datore: target contracts_swing_consolidated
#     dello store data_pipeline/_targets_residence_lake (formato qs).
#   - Controllo del numero di transizioni: target transitions_8day dello
#     stesso store.
#   - Nomi dei gruppi e delle sezioni ATECO: ref.sl2_dom_ateco_gruppo (dominio
#     dei gruppi del campo COB ATECO_GRUPPO) e, per i codici assenti dal
#     dominio, ref.ateco_2022.
#
# Definizione (dal codice di data_pipeline, riferimenti a file e righe)
#   Perimetro, periodo, episodi e transizioni sono quelli delle matrici per
#   professione e per settore del pacchetto (data-raw/profession_matrix_lombardia.R,
#   data-raw/sector_profession_matrix_lombardia.R):
#   - Perimetro territoriale: rapporti di lavoratori con comune di residenza
#     in Lombardia (_targets_residence.R:166-185); periodo: rapporti con fine
#     >= 2016-06-30 (_targets_residence.R:109-119).
#   - Episodi: contracts_swing_consolidated è l'ingresso del target
#     data_consolidated (_targets_residence.R:273-293), cioè i rapporti già
#     ridotti con vecshift, con la qualifica ricodificata alla moda entro il
#     datore e le oscillazioni A -> B -> A ricondotte ad A
#     (_targets_residence.R:224-269). Qui si ripete l'accorpamento di
#     consolidate_and_enrich_final() (R/data_loading.R:346-450):
#       * durata convertita in giorni (_targets_residence.R:279-283) e
#         colonne a bassa cardinalità convertite in fattori
#         (R/data_loading.R:365-385);
#       * longworkR::consolidate_by_employer(employer_var = "datore",
#         variable_handling = "first") (R/data_loading.R:387-402);
#       * longworkR::consolidate_short_gaps(variable_handling = "first")
#         (R/data_loading.R:412-428), con max_gap_days = 8 predefinito.
#     La pipeline elimina il datore fra i due passi (R/data_loading.R:400-401);
#     qui resta. Con variable_handling = "first" il datore di un episodio
#     accorpato per pause brevi è quello del primo rapporto dell'episodio,
#     come il settore e la professione delle altre matrici.
#     L'arricchimento geografico (add_geo_and_ateco()) e la ricodifica dei
#     CPI (_targets_residence.R:295-309) non cambiano le righe e non servono.
#   - Transizione chiusa: coppia di episodi di lavoro (arco > 0) consecutivi
#     della stessa persona, ordinati per inizio, con tipologia contrattuale
#     dell'episodio successivo non mancante; datore di origine quello
#     dell'episodio che termina, datore di destinazione quello dell'episodio
#     successivo (compute_closed_transitions(), R/transitions.R:160-246).
#   - "8day": si tengono le transizioni chiuse con più di 8 giorni fra la
#     fine dell'episodio di origine e l'inizio del successivo
#     (_targets_residence.R:644-650, target transitions_8day). Lo script
#     verifica che il loro numero coincida con quello delle transizioni
#     chiuse di transitions_8day e si ferma se non coincide.
#   - Avviamento: rapporto di cob.rapporti_pipeline con inizio fra
#     2016-06-30 e 2026-06-30 (estremi inclusi) e comune del lavoratore
#     (comune_lavoratore) lombardo (COD_COMUNE di ref.sl2_dom_territoriale
#     con DES_REGIONE_PAUT = "LOMBARDIA").
#   - Nodi: i 10.000 datori con più avviamenti, in ordine decrescente; a
#     pari avviamenti decide l'ordine dell'identificativo, così la classifica
#     è deterministica.
#   - Matrice: righe = datore di origine, colonne = datore di destinazione,
#     conteggio delle transizioni 8day con entrambi gli estremi fra i nodi.
#     La diagonale conta le transizioni fra due episodi dello stesso datore
#     separati da più di 8 giorni. La classifica usa gli avviamenti, la
#     matrice le transizioni fra episodi.
#   - Etichette: "D<rango a 5 cifre> – <codice gruppo ATECO> <nome del
#     gruppo>", con il trattino lungo U+2013. Il gruppo è quello modale fra
#     gli avviamenti del datore (a pari frequenza il codice minore; i valori
#     mancanti non contano). Le etichette non contengono identificativi.
#     I gruppi assenti sia dal dominio sia da ref.ateco_2022 restano
#     etichettati con il solo codice, come in data-raw/sector_matrix_lombardia.R
#     (nella versione letta: 19 codici, per esempio 41.0, 90.3, 80.0, che
#     sembrano della classificazione ATECO 2025, in 784 nodi).
#
# Trasformazioni applicate qui
#   0. si decodificano le entità HTML eventualmente presenti nei nomi dei
#      gruppi;
#   1. si tolgono i nodi con totale nullo sia in riga sia in colonna; un
#      nodo solo di origine o solo di destinazione resta. Il rango
#      nell'etichetta resta quello della classifica;
#   2. si aggiungono la riga e la colonna dei totali, etichettate "Total"
#      come i margini che moneca_fast() aggiunge da sé (R/moneca_fast.R).
#   La matrice resta una dgCMatrix con conteggi double senza parte
#   frazionaria (verificato sotto).
#
# Risultati nella versione letta (lake snapshot 487 del 2026-12-10; store del
# 2026-09-24)
#   - Avviamenti: 20.196.572 di 1.080.447 datori; i primi 10.000 (soglia 252
#     avviamenti; 33 datori alla soglia, 18 dentro la classifica) ne
#     raccolgono 10.783.928, il 53,4%.
#   - Transizioni chiuse 8day ricostruite: 7.718.812, uguali a quelle di
#     transitions_8day. Con entrambi gli estremi fra i 10.000: 2.689.836
#     (34,8%); con almeno un estremo: 4.604.889 (59,7%).
#   - Matrice: 10.001 x 10.001 con i totali; 842.968 celle non nulle nel
#     nucleo (densità 0,84%); diagonale 45,7% delle transizioni; nessun nodo
#     rimosso (una riga vuota, nessuna colonna vuota).
#
# Riservatezza
#   Lo script non stampa e non salva in inst/ alcun identificativo di datore
#   o di lavoratore. La chiave rango -> datore e le quote si salvano fuori
#   dal repository, in ../reference/moneca/scalabilita_fast2/
#   (chiave_datori.rds, quote_datori.rds) insieme al profilo dei datori
#   (profilo_datori.rds: sezione, divisione e gruppo ATECO e avviamenti per
#   grande gruppo professionale CP2021, chiave = rango ed etichetta).
#
# Data di estrazione: 2026-12-20.
#
# Esecuzione: dalla radice del pacchetto, con DATALAKE_DIR impostata in
#   ~/.Renviron (servono 15-20 GB di memoria),
#   R_PROFILE_USER=/dev/null Rscript data-raw/employer_matrix_lombardia.R

# 1. Ambiente e percorsi -----

readRenviron("~/.Renviron")

store <- file.path(
  "..",
  "data_pipeline",
  "_targets_residence_lake"
)
output_path <- file.path("inst", "extdata", "employer_matrix_lombardia.rds")
reference_dir <- file.path("..", "reference", "moneca", "scalabilita_fast2")
chiave_path <- file.path(reference_dir, "chiave_datori.rds")
quote_path <- file.path(reference_dir, "quote_datori.rds")
profilo_path <- file.path(reference_dir, "profilo_datori.rds")

n_nodi <- 10000L
data_min <- as.Date("2016-06-30")
data_max <- as.Date("2026-06-30")
separatore <- " \u2013 "
pattern_id <- "[0-9]{11}|[0-9a-f]{32}"

for (pkg in c("dlake", "Matrix", "data.table", "targets", "longworkR")) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop(sprintf("Il pacchetto '%s' non è installato.", pkg))
  }
}
lake_dir <- Sys.getenv("DATALAKE_DIR")
if (!nzchar(lake_dir) || !dir.exists(lake_dir)) {
  stop(
    "Data lake non raggiungibile: DATALAKE_DIR non è impostata o non esiste."
  )
}
if (
  !file.exists("DESCRIPTION") ||
    !identical(unname(read.dcf("DESCRIPTION")[, "Package"]), "moneca")
) {
  stop("Eseguire lo script dalla radice del pacchetto moneca.")
}
if (!dir.exists(store)) {
  stop(sprintf("Store targets non trovato: '%s'.", store))
}
dir.create(reference_dir, recursive = TRUE, showWarnings = FALSE)

library(data.table)

t_inizio <- proc.time()
invisible(gc(reset = TRUE))
tempi <- list()
segna_tempo <- function(fase) {
  tempi[[fase]] <<- (proc.time() - t_inizio)[["elapsed"]]
  message(sprintf("[%7.1f s] %s", tempi[[fase]], fase))
}

# 2. Classifica dei datori per avviamenti -----

sql_avviamenti <- "
  WITH lomb AS (
    SELECT DISTINCT COD_COMUNE
    FROM ref.sl2_dom_territoriale
    WHERE DES_REGIONE_PAUT = 'LOMBARDIA'
  ),
  avv AS (
    SELECT r.datore, r.ateco_gruppo, r.qualifica
    FROM cob.rapporti_pipeline r
    JOIN lomb ON r.comune_lavoratore = lomb.COD_COMUNE
    WHERE r.inizio >= ? AND r.inizio <= ?
  )
"

con <- dlake::lake_connect(read_only = TRUE)

totali_avv <- dlake::lake_query(
  paste(
    sql_avviamenti,
    "SELECT count(*) AS n_avviamenti,
            count(datore) AS n_con_datore,
            count(DISTINCT datore) AS n_datori
     FROM avv"
  ),
  params = list(data_min, data_max),
  con = con
)
versione_lake <- attr(totali_avv, "lake_versione")

# CTE della classifica, riusata dalla query dei grandi gruppi professionali.
sql_primi <- ", conteggi AS (
       SELECT datore, count(*) AS avviamenti
       FROM avv
       WHERE datore IS NOT NULL
       GROUP BY datore
     ),
     ordinati AS (
       SELECT datore, avviamenti,
              row_number() OVER (ORDER BY avviamenti DESC, datore) AS rango
       FROM conteggi
     ),
     primi AS (
       SELECT * FROM ordinati WHERE rango <= ?
     )"

classifica <- dlake::lake_query(
  paste(
    sql_avviamenti,
    sql_primi,
    ", gruppi AS (
       SELECT a.datore, a.ateco_gruppo, count(*) AS k
       FROM avv a
       JOIN primi p ON a.datore = p.datore
       WHERE a.ateco_gruppo IS NOT NULL AND trim(a.ateco_gruppo) <> ''
       GROUP BY a.datore, a.ateco_gruppo
     ),
     moda AS (
       SELECT datore, ateco_gruppo
       FROM (
         SELECT datore, ateco_gruppo,
                row_number() OVER (
                  PARTITION BY datore ORDER BY k DESC, ateco_gruppo
                ) AS ord
         FROM gruppi
       )
       WHERE ord = 1
     )
     SELECT p.rango, p.datore, p.avviamenti, m.ateco_gruppo
     FROM primi p
     LEFT JOIN moda m ON p.datore = m.datore
     ORDER BY p.rango"
  ),
  params = list(data_min, data_max, n_nodi),
  con = con
)

# Pareggi alla soglia: quanti datori hanno lo stesso numero di avviamenti
# del 10.000-esimo, dentro e fuori dalla classifica.
soglia <- classifica[rango == n_nodi, avviamenti]
pareggi <- dlake::lake_query(
  paste(
    sql_avviamenti,
    "SELECT count(*) AS n FROM (
       SELECT datore FROM avv WHERE datore IS NOT NULL
       GROUP BY datore HAVING count(*) = ?
     )"
  ),
  params = list(data_min, data_max, soglia),
  con = con
)$n

# Avviamenti dei 10.000 datori per grande gruppo professionale (prima cifra
# della qualifica CP2021); qualifica mancante o vuota -> NULL.
avv_gg <- dlake::lake_query(
  paste(
    sql_avviamenti,
    sql_primi,
    "SELECT p.rango,
            CASE WHEN a.qualifica IS NULL OR trim(a.qualifica) = ''
                 THEN NULL ELSE left(trim(a.qualifica), 1) END AS grande_gruppo,
            count(*) AS n_avviamenti
     FROM avv a
     JOIN primi p ON a.datore = p.datore
     GROUP BY 1, 2
     ORDER BY 1, 2"
  ),
  params = list(data_min, data_max, n_nodi),
  con = con
)

# Nomi dei gruppi e delle sezioni ATECO.
dom_gruppi <- dlake::lake_query(
  "SELECT COD_GRUPPO AS codice, DES_GRUPPO AS nome FROM ref.sl2_dom_ateco_gruppo",
  con = con
)
ateco_2022 <- dlake::lake_query("SELECT * FROM ref.ateco_2022", con = con)
dlake::lake_disconnect(con)
setnames(ateco_2022, 1:2, c("codice", "nome"))

setDT(classifica)
# DuckDB restituisce i conteggi BIGINT come double: tornano interi.
classifica[, `:=`(
  rango = as.integer(rango),
  avviamenti = as.integer(avviamenti)
)]
stopifnot(
  nrow(classifica) == n_nodi,
  identical(classifica$rango, seq_len(n_nodi)),
  !anyNA(classifica$datore),
  !anyDuplicated(classifica$datore),
  !is.unsorted(rev(classifica$avviamenti))
)
segna_tempo("classifica")

# 2.1 Decodifica delle entità HTML nei nomi -----

# Stessa funzione di data-raw/profession_matrix_lombardia.R.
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
      "Entità HTML non gestite nei nomi: ",
      paste0("&", sconosciute, ";", collapse = ", ")
    )
  }
  for (nome in setdiff(names(entita), "amp")) {
    x <- gsub(paste0("&", nome, ";"), entita[[nome]], x, fixed = TRUE)
  }
  gsub("&amp;", "&", x, fixed = TRUE)
}

# 2.2 Gruppo, divisione e sezione ATECO di ogni nodo -----

dom_gruppi[, nome := decodifica_entita_html(trimws(nome))]
ateco_2022[, `:=`(
  codice = trimws(codice),
  nome = decodifica_entita_html(trimws(nome))
)]

classifica[, ateco_gruppo := trimws(ateco_gruppo)]
classifica[
  dom_gruppi,
  on = list(ateco_gruppo = codice),
  nome_gruppo := i.nome
]
classifica[
  is.na(nome_gruppo) & !is.na(ateco_gruppo),
  nome_gruppo := ateco_2022[match(ateco_gruppo, ateco_2022$codice), nome]
]
classifica[, divisione := substr(ateco_gruppo, 1L, 2L)]

# Sezioni ATECO 2007 (aggiornamento 2022) per intervalli di divisione.
sezioni <- data.table(
  sezione = c(
    "A",
    "B",
    "C",
    "D",
    "E",
    "F",
    "G",
    "H",
    "I",
    "J",
    "K",
    "L",
    "M",
    "N",
    "O",
    "P",
    "Q",
    "R",
    "S",
    "T",
    "U"
  ),
  da = c(
    1,
    5,
    10,
    35,
    36,
    41,
    45,
    49,
    55,
    58,
    64,
    68,
    69,
    77,
    84,
    85,
    86,
    90,
    94,
    97,
    99
  ),
  a = c(
    3,
    9,
    33,
    35,
    39,
    43,
    47,
    53,
    56,
    63,
    66,
    68,
    75,
    82,
    84,
    85,
    88,
    93,
    96,
    98,
    99
  )
)
sezioni[ateco_2022, on = list(sezione = codice), nome_sezione := i.nome]
div_num <- suppressWarnings(as.integer(classifica$divisione))
idx_sez <- vapply(
  div_num,
  function(d) {
    if (is.na(d)) {
      return(NA_integer_)
    }
    w <- which(sezioni$da <= d & sezioni$a >= d)
    if (length(w) == 1L) w else NA_integer_
  },
  integer(1)
)
classifica[, `:=`(
  sezione = sezioni$sezione[idx_sez],
  nome_sezione = sezioni$nome_sezione[idx_sez],
  nome_divisione = ateco_2022[match(divisione, ateco_2022$codice), nome]
)]

classifica[,
  etichetta := sprintf(
    "D%05d%s%s",
    rango,
    separatore,
    fifelse(
      is.na(ateco_gruppo),
      "ATECO n.d.",
      fifelse(
        is.na(nome_gruppo),
        ateco_gruppo,
        paste(ateco_gruppo, nome_gruppo)
      )
    )
  )
]
stopifnot(
  !anyDuplicated(classifica$etichetta),
  !any(grepl(pattern_id, classifica$etichetta)),
  !any(grepl("&[a-zA-Z]+;|&#[0-9]+;", classifica$etichetta))
)

# 2.3 Profilo dei datori: settore e grandi gruppi professionali -----

# Il dominio delle qualifiche del lake (ref.sl2_dom_qualifica_cp2021) ha solo
# il livello a 3 cifre: i nomi dei grandi gruppi sono quelli della
# classificazione ISTAT CP2021.
grandi_gruppi <- data.table(
  grande_gruppo = as.character(1:9),
  nome_grande_gruppo = c(
    "Legislatori, imprenditori e alta dirigenza",
    "Professioni intellettuali, scientifiche e di elevata specializzazione",
    "Professioni tecniche",
    "Professioni esecutive nel lavoro d'ufficio",
    "Professioni qualificate nelle attività commerciali e nei servizi",
    "Artigiani, operai specializzati e agricoltori",
    paste(
      "Conduttori di impianti, operai di macchinari fissi e mobili",
      "e conducenti di veicoli"
    ),
    "Professioni non qualificate",
    "Forze armate"
  )
)

setDT(avv_gg)
avv_gg[, `:=`(
  rango = as.integer(rango),
  n_avviamenti = as.integer(n_avviamenti)
)]
avv_gg[
  grandi_gruppi,
  on = "grande_gruppo",
  nome_grande_gruppo := i.nome_grande_gruppo
]
avv_gg[is.na(grande_gruppo), nome_grande_gruppo := "Qualifica n.d."]
avv_gg[, etichetta := classifica$etichetta[rango]]
setcolorder(avv_gg, c("rango", "etichetta"))
stopifnot(
  all(avv_gg$grande_gruppo %in% c(grandi_gruppi$grande_gruppo, NA)),
  identical(
    avv_gg[, list(n = sum(n_avviamenti)), keyby = rango]$n,
    classifica$avviamenti
  )
)

# Grande gruppo modale (fra quelli noti; a parità il codice minore) e sua
# quota sugli avviamenti del datore.
gg_modale <- avv_gg[!is.na(grande_gruppo)][
  order(rango, -n_avviamenti, grande_gruppo)
][, .SD[1L], by = rango]
profilo_nodi <- classifica[, list(
  rango,
  etichetta,
  avviamenti,
  sezione,
  nome_sezione,
  divisione,
  nome_divisione,
  ateco_gruppo,
  nome_gruppo
)]
profilo_nodi[
  gg_modale,
  on = "rango",
  `:=`(
    gg_modale = i.grande_gruppo,
    nome_gg_modale = i.nome_grande_gruppo,
    avviamenti_gg_modale = i.n_avviamenti
  )
]
profilo_nodi[, quota_gg_modale := avviamenti_gg_modale / avviamenti]

# Gruppi assenti da entrambi i domini (codici che sembrano ATECO 2025): il
# nome ripiega su quello della divisione (prefisso a 2 cifre), segnalato.
profilo_nodi[, `:=`(
  gruppo_senza_nome = !is.na(ateco_gruppo) & is.na(nome_gruppo),
  nome_gruppo_o_divisione = fifelse(
    is.na(nome_gruppo),
    paste0(nome_divisione, " (nome della divisione)"),
    nome_gruppo
  )
)]
stopifnot(!anyNA(profilo_nodi$nome_gruppo_o_divisione))

profilo_datori <- list(
  descrizione = paste(
    "Profilo dei 10.000 datori della matrice employer_matrix_lombardia.rds:",
    "settore ATECO (sezione, divisione, gruppo modale) e avviamenti per",
    "grande gruppo professionale CP2021, stesso perimetro e periodo della",
    "classifica. Nessun identificativo: chiave = rango ed etichetta."
  ),
  lake_versione = versione_lake,
  periodo = c(data_min, data_max),
  nodi = profilo_nodi,
  avviamenti_grande_gruppo = avv_gg,
  grandi_gruppi = grandi_gruppi
)
# Controllo sulle sole colonne di testo: quelle numeriche, convertite in
# testo, darebbero falsi positivi (per esempio le cifre decimali delle quote).
ha_identificativi <- function(d) {
  testo <- Filter(is.character, as.list(d))
  any(vapply(testo, function(x) any(grepl(pattern_id, x)), logical(1)))
}
stopifnot(!ha_identificativi(profilo_nodi), !ha_identificativi(avv_gg))
saveRDS(profilo_datori, profilo_path, compress = "xz")
segna_tempo("profilo datori")

# 3. Episodi di lavoro con il datore -----

n_chiuse_store <- local({
  t8 <- targets::tar_read(transitions_8day, store = store)
  setDT(t8)
  t8[is_closed == TRUE, .N]
})
segna_tempo("lettura transitions_8day")

dt <- targets::tar_read(contracts_swing_consolidated, store = store)
setDT(dt)
n_righe_ingresso <- nrow(dt)
segna_tempo("lettura contracts_swing_consolidated")

# Copertura: quota dei 10.000 datori presenti fra gli episodi (stesso spazio
# di identificativi del lake).
copertura_chiave <- mean(classifica$datore %chin% dt$datore)
if (copertura_chiave < 0.99) {
  stop(sprintf(
    "Solo il %.1f%% dei datori in classifica compare negli episodi.",
    100 * copertura_chiave
  ))
}

# Stesse conversioni di _targets_residence.R:279-283 e
# R/data_loading.R:360-385.
if (inherits(dt[["durata"]], "difftime")) {
  dt[, durata := as.numeric(durata, units = "days")]
}
dt[, inizio := as.IDate(inizio)]
dt[, fine := as.IDate(fine)]
factor_cols <- intersect(
  c("sesso", "istruzione", "qualifica", "ateco", "COD_TIPOLOGIA_CONTRATTUALE"),
  names(dt)
)
for (col in factor_cols) {
  set(dt, j = col, value = as.factor(dt[[col]]))
}

dt <- longworkR::consolidate_by_employer(
  dt,
  employer_var = "datore",
  variable_handling = "first"
)
n_righe_datore <- nrow(dt)
invisible(gc())
segna_tempo("consolidate_by_employer")

dt <- longworkR::consolidate_short_gaps(dt, variable_handling = "first")
n_righe_finali <- nrow(dt)
invisible(gc())
segna_tempo("consolidate_short_gaps")

# 4. Transizioni chiuse e filtro 8 giorni -----

# Come compute_closed_transitions() (R/transitions.R:178-246).
ep <- dt[arco > 0, list(cf, inizio, fine, datore, COD_TIPOLOGIA_CONTRATTUALE)]
rm(dt)
invisible(gc())
n_episodi <- nrow(ep)
setorder(ep, cf, inizio)
ep[,
  `:=`(
    next_contract = shift(COD_TIPOLOGIA_CONTRATTUALE, type = "lead"),
    next_inizio = shift(inizio, type = "lead"),
    next_datore = shift(datore, type = "lead")
  ),
  by = cf
]
tr <- ep[
  !is.na(next_contract),
  list(
    da = datore,
    a = next_datore,
    pausa = as.numeric(next_inizio - fine)
  )
]
rm(ep)
invisible(gc())
n_chiuse_tutte <- nrow(tr)
tr <- tr[pausa > 8]
n_chiuse_8 <- nrow(tr)
segna_tempo("transizioni")

if (n_chiuse_8 != n_chiuse_store) {
  stop(sprintf(
    paste0(
      "Le transizioni chiuse 8day ricostruite (%d) non coincidono con ",
      "quelle di transitions_8day (%d)."
    ),
    n_chiuse_8,
    n_chiuse_store
  ))
}

# 5. Quote -----

tr[, `:=`(
  r_da = match(da, classifica$datore),
  r_a = match(a, classifica$datore)
)]
n_da_na <- tr[is.na(da), .N]
n_a_na <- tr[is.na(a), .N]
n_entrambi <- tr[!is.na(r_da) & !is.na(r_a), .N]
n_almeno_uno <- tr[!is.na(r_da) | !is.na(r_a), .N]
n_stesso_datore <- tr[!is.na(da) & da == a, .N]
n_diagonale <- tr[!is.na(r_da) & r_da == r_a, .N]

avv_primi <- sum(classifica$avviamenti)
quote <- list(
  a_avviamenti = avv_primi / totali_avv$n_avviamenti,
  b_entrambi = n_entrambi / n_chiuse_8,
  c_almeno_uno = n_almeno_uno / n_chiuse_8
)
stopifnot(quote$b_entrambi <= quote$c_almeno_uno)

# 6. Matrice -----

coppie <- tr[!is.na(r_da) & !is.na(r_a), list(n = .N), by = list(r_da, r_a)]
rm(tr)
invisible(gc())

mx <- Matrix::sparseMatrix(
  i = coppie$r_da,
  j = coppie$r_a,
  x = as.numeric(coppie$n),
  dims = c(n_nodi, n_nodi),
  dimnames = list(classifica$etichetta, classifica$etichetta)
)
stopifnot(inherits(mx, "dgCMatrix"), sum(mx) == n_entrambi)

righe_tot <- Matrix::rowSums(mx)
colonne_tot <- Matrix::colSums(mx)
n_righe_vuote <- sum(righe_tot == 0)
n_colonne_vuote <- sum(colonne_tot == 0)
vuoti <- righe_tot == 0 & colonne_tot == 0
n_rimossi <- sum(vuoti)
core <- mx[!vuoti, !vuoti, drop = FALSE]

stopifnot(
  all(core@x == round(core@x)),
  all(core@x > 0),
  sum(core) < .Machine$integer.max
)
nomi <- c(rownames(core), "Total")
employer_matrix_lombardia <- rbind(
  cbind(core, Total = Matrix::rowSums(core)),
  Total = c(Matrix::colSums(core), sum(core))
)
employer_matrix_lombardia <- methods::as(
  employer_matrix_lombardia,
  "generalMatrix"
)
employer_matrix_lombardia <- methods::as(
  employer_matrix_lombardia,
  "CsparseMatrix"
)
dimnames(employer_matrix_lombardia) <- list(nomi, nomi)
segna_tempo("matrice")

# 7. Controlli -----

em <- employer_matrix_lombardia
n <- nrow(em)
core_out <- em[-n, -n]
stopifnot(
  inherits(em, "dgCMatrix"),
  n == n_nodi - n_rimossi + 1L,
  ncol(em) == n,
  is.double(em@x),
  !anyNA(em@x),
  all(em@x >= 0),
  all(em@x == round(em@x)),
  identical(rownames(em), colnames(em)),
  !anyDuplicated(rownames(em)),
  identical(rownames(em)[n], "Total"),
  !any(grepl(pattern_id, nomi)),
  !any(grepl("&[a-zA-Z]+;|&#[0-9]+;", nomi)),
  all(grepl("^D[0-9]{5} \u2013 ", nomi[-n])),
  identical(unname(em[n, -n]), unname(Matrix::colSums(core_out))),
  identical(unname(em[-n, n]), unname(Matrix::rowSums(core_out))),
  em[n, n] == sum(core_out),
  em[n, n] == n_entrambi,
  sum(Matrix::diag(core_out)) == n_diagonale
)

nnz_core <- Matrix::nnzero(core_out)
n_core <- n - 1L
message(sprintf(
  paste0(
    "Matrice %d x %d (dgCMatrix, %s celle non nulle nel nucleo, densità ",
    "%.3f%%); transizioni %s; diagonale %.1f%%; nodi rimossi %d; ",
    "righe vuote %d, colonne vuote %d."
  ),
  n,
  n,
  format(nnz_core, big.mark = ".", decimal.mark = ","),
  100 * nnz_core / (as.numeric(n_core) * n_core),
  format(em[n, n], big.mark = ".", decimal.mark = ",", scientific = FALSE),
  100 * n_diagonale / em[n, n],
  n_rimossi,
  n_righe_vuote,
  n_colonne_vuote
))
message(sprintf(
  paste0(
    "Quote: (a) avviamenti %.2f%%, (b) entrambi gli estremi %.2f%%, ",
    "(c) almeno un estremo %.2f%%; transizioni chiuse 8day %s (coincide ",
    "con transitions_8day)."
  ),
  100 * quote$a_avviamenti,
  100 * quote$b_entrambi,
  100 * quote$c_almeno_uno,
  format(n_chiuse_8, big.mark = ".", decimal.mark = ",")
))

# 8. Salvataggio -----

dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(employer_matrix_lombardia, output_path, compress = "xz")
segna_tempo("salvataggio matrice")

# Chiave rango -> datore: solo fuori dal repository.
saveRDS(
  classifica[, list(rango, datore, avviamenti, ateco_gruppo)],
  chiave_path,
  compress = "xz"
)

# Descrizione dei nodi, senza identificativi.
nodi <- classifica[, list(
  rango,
  etichetta,
  avviamenti,
  ateco_gruppo,
  nome_gruppo,
  divisione,
  nome_divisione,
  sezione,
  nome_sezione
)]
nodi[, `:=`(
  uscite = as.numeric(righe_tot),
  entrate = as.numeric(colonne_tot),
  diagonale = as.numeric(Matrix::diag(mx)),
  in_matrice = !vuoti
)]
stopifnot(!ha_identificativi(nodi))

memoria <- gc()
quote_datori <- list(
  data_estrazione = Sys.Date(),
  lake_versione = versione_lake,
  store = normalizePath(store),
  parametri = list(
    n_nodi = n_nodi,
    data_min = data_min,
    data_max = data_max,
    max_gap_days = 8L,
    pausa_minima_esclusa = 8L
  ),
  avviamenti = list(
    totale = totali_avv$n_avviamenti,
    con_datore = totali_avv$n_con_datore,
    n_datori = totali_avv$n_datori,
    primi = avv_primi,
    soglia = soglia,
    datori_alla_soglia = pareggi,
    datori_alla_soglia_in_classifica = classifica[avviamenti == soglia, .N]
  ),
  transizioni = list(
    righe_ingresso = n_righe_ingresso,
    righe_dopo_datore = n_righe_datore,
    righe_finali = n_righe_finali,
    episodi_lavoro = n_episodi,
    chiuse_tutte = n_chiuse_tutte,
    chiuse_8day = n_chiuse_8,
    chiuse_8day_store = n_chiuse_store,
    controllo_superato = n_chiuse_8 == n_chiuse_store,
    origine_senza_datore = n_da_na,
    destinazione_senza_datore = n_a_na,
    entrambi_in_classifica = n_entrambi,
    almeno_uno_in_classifica = n_almeno_uno,
    stesso_datore = n_stesso_datore,
    diagonale = n_diagonale
  ),
  quote = quote,
  copertura_chiave = copertura_chiave,
  matrice = list(
    file = output_path,
    dimensione_file = file.size(output_path),
    dim = dim(em),
    nodi = n_core,
    nnz_nucleo = nnz_core,
    nnz_con_totali = Matrix::nnzero(em),
    densita_nucleo = nnz_core / (as.numeric(n_core) * n_core),
    righe_vuote = n_righe_vuote,
    colonne_vuote = n_colonne_vuote,
    nodi_rimossi = n_rimossi,
    quota_diagonale = n_diagonale / n_entrambi,
    quantili_uscite = quantile(righe_tot, c(0, .1, .25, .5, .75, .9, .99, 1)),
    quantili_entrate = quantile(
      colonne_tot,
      c(0, .1, .25, .5, .75, .9, .99, 1)
    ),
    quantili_celle = quantile(core_out@x, c(0, .25, .5, .75, .9, .99, 1))
  ),
  nodi = nodi,
  esecuzione = list(
    tempi_cumulati_s = unlist(tempi),
    gc_max_mb = sum(memoria[, ncol(memoria)])
  )
)
saveRDS(quote_datori, quote_path, compress = "xz")
segna_tempo("fine")
message(sprintf(
  "Salvato %s (%.2f MB); picco della memoria gestita da R %.1f GB.",
  output_path,
  file.size(output_path) / 1024^2,
  quote_datori$esecuzione$gc_max_mb / 1024
))
