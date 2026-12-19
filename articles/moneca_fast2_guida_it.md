# moneca_fast2(): funzionamento e applicazione alla mobilità tra professioni in Lombardia

``` r

library(moneca)
library(ggplot2)
library(ggraph)
library(igraph)

# Formattazione dei numeri all'italiana
fmt_n <- function(x) {
  format(round(x), big.mark = ".", decimal.mark = ",", scientific = FALSE,
         trim = TRUE)
}
fmt_d <- function(x, d = 1) {
  formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
}
fmt_p <- function(x, d = 1) paste0(fmt_d(100 * x, d), "%")
# Matrice di numeri come testo, con le celle mancanti vuote
fmt_mat <- function(m, d = 2) {
  out <- ifelse(is.na(m), "", fmt_d(m, d))
  matrix(out, nrow(m), dimnames = dimnames(m))
}

# Palette Okabe-Ito, leggibile da chi ha deficit nella visione dei colori
okabe_ito <- c("#E69F00", "#56B4E9", "#009E73", "#F0E442",
               "#0072B2", "#D55E00", "#CC79A7", "#000000")
```

## 1. Introduzione

MONECA (*Mobility Network Clustering Analysis*) cerca gruppi di
posizioni, qui professioni, tra le quali gli spostamenti sono più
frequenti di quanto ci si aspetterebbe se ogni persona scegliesse la
destinazione a caso, in proporzione alla dimensione delle professioni. I
gruppi sono costruiti a più livelli: al primo livello ogni professione è
un’unità a sé; al secondo le professioni si uniscono in gruppi; al terzo
i gruppi si uniscono in gruppi più ampi, e così via.

Il pacchetto offre tre funzioni che eseguono questo procedimento:

- [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  è l’implementazione di riferimento. Per decidere se due gruppi possono
  unirsi elenca le *cliques* della rete, cioè gli insiemi di professioni
  in cui ogni coppia è collegata.
- [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  segue lo stesso schema con alcune ottimizzazioni e opzioni aggiuntive.
- [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  produce, con le impostazioni predefinite, lo stesso risultato di
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
  ma non elenca le cliques: controlla direttamente le coppie di
  professioni interessate da ogni unione.

La vignetta descrive il funzionamento di
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
passo per passo su un esempio di sei categorie, poi la applica alla
mobilità tra professioni dei lavoratori residenti in Lombardia.

## 2. Funzionamento passo per passo

### 2.1 Un esempio di sei categorie

La tabella di mobilità ha una riga per la categoria di origine e una
colonna per la categoria di destinazione. Ogni cella conta le
transizioni da una categoria all’altra; la diagonale conta chi resta
nella stessa categoria. L’ultima riga e l’ultima colonna contengono i
totali, come richiesto da
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) e
da
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md).

``` r

nomi <- c("A", "B", "C", "D", "E", "F")
conteggi <- matrix(c(
  # A   B   C   D   E   F
   50, 40, 18, 15, 12,  2,  # da A
   36, 50, 14, 15, 22,  3,  # da B
   17, 13, 50, 30, 14,  3,  # da C
   14, 14, 28, 50, 14,  9,  # da D
   12, 20, 14, 14, 50,  4,  # da E
    2,  3,  3,  8,  4, 50   # da F
), nrow = 6, byrow = TRUE, dimnames = list(nomi, nomi))

# Aggiunta della riga e della colonna dei totali
toy <- rbind(
  cbind(conteggi, Total = rowSums(conteggi)),
  Total = c(colSums(conteggi), sum(conteggi))
)
knitr::kable(toy, caption = "Tabella di mobilità dell'esempio, con i totali")
```

|       |   A |   B |   C |   D |   E |   F | Total |
|:------|----:|----:|----:|----:|----:|----:|------:|
| A     |  50 |  40 |  18 |  15 |  12 |   2 |   137 |
| B     |  36 |  50 |  14 |  15 |  22 |   3 |   140 |
| C     |  17 |  13 |  50 |  30 |  14 |   3 |   127 |
| D     |  14 |  14 |  28 |  50 |  14 |   9 |   129 |
| E     |  12 |  20 |  14 |  14 |  50 |   4 |   114 |
| F     |   2 |   3 |   3 |   8 |   4 |  50 |    70 |
| Total | 131 | 140 | 127 | 132 | 116 |  71 |   717 |

Tabella di mobilità dell’esempio, con i totali {.table}

### 2.2 Pesi: transizioni osservate rispetto alle attese

Il peso di una coppia di categorie confronta le transizioni osservate
con quelle attese. La funzione
[`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md)
esegue questi passaggi:

1.  calcola le transizioni attese da *i* a *j* come (totale della riga
    *i*) × (totale della colonna *j*) / (totale generale): è il numero
    di transizioni che si avrebbe se la destinazione non dipendesse
    dall’origine;
2.  divide le transizioni osservate per quelle attese; un valore pari a
    1 indica un flusso uguale all’atteso, un valore pari a 2 un flusso
    doppio;
3.  somma il rapporto da *i* a *j* con quello da *j* a *i*, così il peso
    della coppia non dipende dalla direzione (simmetrizzazione);
4.  esclude le coppie il cui peso è inferiore alla soglia `cut.off`
    (predefinita 1), impostandole a valore mancante;
5.  esclude la diagonale: chi resta nella stessa categoria non crea
    collegamenti.

Con la soglia predefinita, una coppia resta nella rete se la somma dei
due rapporti osservati/attesi è almeno 1.

``` r

# Rapporti osservati/attesi nelle due direzioni, senza soglia
oa <- weight.matrix(toy, cut.off = 0, symmetric = FALSE)

# Pesi simmetrici con la soglia predefinita
w_toy <- weight.matrix(toy)

knitr::kable(fmt_mat(oa), align = "r",
             caption = "Rapporto osservati/attesi (riga = origine)")
```

|     |    A |    B |    C |    D |    E |    F |
|:----|-----:|-----:|-----:|-----:|-----:|-----:|
| A   |      | 1,50 | 0,74 | 0,59 | 0,54 | 0,15 |
| B   | 1,41 |      | 0,56 | 0,58 | 0,97 | 0,22 |
| C   | 0,73 | 0,52 |      | 1,28 | 0,68 | 0,24 |
| D   | 0,59 | 0,56 | 1,23 |      | 0,67 | 0,70 |
| E   | 0,58 | 0,90 | 0,69 | 0,67 |      | 0,35 |
| F   | 0,16 | 0,22 | 0,24 | 0,62 | 0,35 |      |

Rapporto osservati/attesi (riga = origine) {.table}

``` r

knitr::kable(fmt_mat(w_toy), align = "r",
             caption = "Pesi simmetrici dopo la soglia (vuoto = escluso)")
```

|     |    A |    B |    C |    D |    E |    F |
|:----|-----:|-----:|-----:|-----:|-----:|-----:|
| A   |      | 2,90 | 1,47 | 1,19 | 1,12 |      |
| B   | 2,90 |      | 1,09 | 1,14 | 1,87 |      |
| C   | 1,47 | 1,09 |      | 2,51 | 1,37 |      |
| D   | 1,19 | 1,14 | 2,51 |      | 1,34 | 1,33 |
| E   | 1,12 | 1,87 | 1,37 | 1,34 |      |      |
| F   |      |      |      | 1,33 |      |      |

Pesi simmetrici dopo la soglia (vuoto = escluso) {.table}

Per esempio, da A a B si osservano 40 transizioni contro 26,8 attese,
con un rapporto di 1,50; da B ad A il rapporto è 1,41. Il peso della
coppia è la somma, 2,90.

### 2.3 La rete

Due categorie sono collegate se il loro peso non è mancante e non è
zero. Nell’esempio le coppie collegate sono 11 su 15. La categoria F è
collegata soltanto a D.

``` r

# Elenco delle coppie collegate (triangolo inferiore della matrice dei pesi)
coppie <- which(!is.na(w_toy) & lower.tri(w_toy), arr.ind = TRUE)
archi_df <- data.frame(
  from = nomi[coppie[, 1]],
  to = nomi[coppie[, 2]],
  peso = w_toy[coppie]
)
g_toy <- graph_from_data_frame(archi_df, directed = FALSE,
                               vertices = data.frame(name = nomi))

# Posizioni fisse: A-E ai vertici di un pentagono, F all'esterno vicino a D
angoli <- pi / 2 + 2 * pi * (0:4) / 5
posizioni <- data.frame(
  x = c(cos(angoli[c(1, 2, 4, 5, 3)]), 2),
  y = c(sin(angoli[c(1, 2, 4, 5, 3)]), -0.6)
)

ggraph(g_toy, layout = "manual", x = posizioni$x, y = posizioni$y) +
  geom_edge_link(aes(width = peso, label = fmt_d(peso, 2)),
                 colour = "grey60", label_size = 3.2,
                 angle_calc = "along", label_dodge = unit(2.5, "mm")) +
  geom_node_point(size = 11, colour = okabe_ito[5]) +
  geom_node_text(aes(label = name), colour = "white", size = 5,
                 fontface = "bold") +
  scale_edge_width(range = c(0.4, 3), guide = "none") +
  coord_cartesian(clip = "off") +
  theme_void()
```

![Rete dell'esempio. Lo spessore e l'etichetta di ogni linea indicano il
peso della coppia.](figures/fast2-rete-giocattolo-1.png)

Rete dell’esempio. Lo spessore e l’etichetta di ogni linea indicano il
peso della coppia.

### 2.4 Gli archi in ordine di peso

L’algoritmo considera le coppie collegate una alla volta, dalla più
forte alla più debole. Entrano in questo elenco solo le coppie con peso
strettamente superiore a `cut.off`.

``` r

archi_ord <- archi_df[order(archi_df$peso, decreasing = TRUE), ]
archi_ord$passo <- seq_len(nrow(archi_ord))
knitr::kable(
  data.frame(Passo = archi_ord$passo,
             Coppia = paste(archi_ord$to, archi_ord$from, sep = "–"),
             Peso = fmt_d(archi_ord$peso, 2)),
  align = "rlr", caption = "Coppie in ordine di peso decrescente"
)
```

| Passo | Coppia | Peso |
|------:|:-------|-----:|
|     1 | A–B    | 2,90 |
|     2 | C–D    | 2,51 |
|     3 | B–E    | 1,87 |
|     4 | A–C    | 1,47 |
|     5 | C–E    | 1,37 |
|     6 | D–E    | 1,34 |
|     7 | D–F    | 1,33 |
|     8 | A–D    | 1,19 |
|     9 | B–D    | 1,14 |
|    10 | A–E    | 1,12 |
|    11 | B–C    | 1,09 |

Coppie in ordine di peso decrescente {.table}

### 2.5 La formazione dei gruppi

Per ogni coppia (arco) dell’elenco si applica una di queste regole:

- **entrambe le categorie sono libere** (non appartengono a un gruppo):
  nasce un nuovo gruppo con le due categorie;
- **le due categorie sono già nello stesso gruppo**: non accade nulla;
- **negli altri casi** si prova a unire il gruppo dell’una con il gruppo
  dell’altra; una categoria libera conta come gruppo di un solo
  elemento. L’unione avviene solo se *ogni* coppia formata da un membro
  del primo gruppo e un membro del secondo è collegata nella rete. Se
  anche una sola coppia manca, l’unione è rifiutata e i due gruppi
  restano separati. Il gruppo risultante prende l’identità del gruppo
  più grande; a parità di dimensione, quella del gruppo creato prima.

Un dettaglio: per il controllo delle coppie conta la rete, nella quale
una coppia è collegata anche se il suo peso è esattamente uguale alla
soglia; l’elenco degli archi da esaminare, invece, contiene solo i pesi
superiori alla soglia.

La funzione seguente riproduce queste regole in poche righe e registra,
per ogni arco, che cosa accade. Ha scopo didattico: il pacchetto usa
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md).

``` r

traccia_fusione <- function(w, cut.off = 1) {
  nomi <- rownames(w)
  # Rete: due categorie sono collegate se il peso non manca e non è zero
  collegate <- !is.na(w) & w != 0
  diag(collegate) <- FALSE
  # Archi da esaminare: triangolo inferiore, peso > cut.off, dal più forte
  w_inf <- w
  w_inf[upper.tri(w_inf)] <- NA
  archi <- which(!is.na(w_inf) & w_inf > cut.off, arr.ind = TRUE)
  archi <- archi[order(w_inf[archi], decreasing = TRUE), , drop = FALSE]

  gruppo <- integer(length(nomi))  # 0 = categoria libera
  scrivi <- function(v) paste0("{", paste(nomi[sort(v)], collapse = ", "), "}")
  traccia <- NULL
  for (i in seq_len(nrow(archi))) {
    a <- archi[i, 1]
    b <- archi[i, 2]
    ga <- gruppo[a]
    gb <- gruppo[b]
    membri_a <- if (ga == 0) a else which(gruppo == ga)
    membri_b <- if (gb == 0) b else which(gruppo == gb)
    if (ga == 0 && gb == 0) {
      gruppo[c(a, b)] <- i  # il gruppo prende il numero del passo
      esito <- paste("nuovo gruppo", scrivi(c(a, b)))
    } else if (ga == gb) {
      esito <- "già nello stesso gruppo: nessun cambiamento"
    } else {
      manca <- which(!collegate[membri_a, membri_b, drop = FALSE],
                     arr.ind = TRUE)
      if (nrow(manca) > 0) {
        esito <- paste0("rifiutata l'unione di ", scrivi(membri_a), " e ",
                        scrivi(membri_b), ": mancano ",
                        paste(nomi[membri_a[manca[, 1]]],
                              nomi[membri_b[manca[, 2]]],
                              sep = "–", collapse = ", "))
      } else {
        # Vince il gruppo più grande (una categoria libera conta 0);
        # a parità, quello creato prima (numero più basso)
        dim_a <- if (ga == 0) 0 else length(membri_a)
        dim_b <- if (gb == 0) 0 else length(membri_b)
        vince <- if (dim_a > dim_b || (dim_a == dim_b && ga < gb)) ga else gb
        gruppo[c(membri_a, membri_b)] <- vince
        esito <- if (ga == 0 || gb == 0) {
          paste0("aggiunta di ", nomi[if (ga == 0) a else b], ": ",
                 scrivi(c(membri_a, membri_b)))
        } else {
          paste0("unione di ", scrivi(membri_a), " e ", scrivi(membri_b),
                 ": ", scrivi(c(membri_a, membri_b)))
        }
      }
    }
    gruppi_ora <- sapply(sort(unique(gruppo[gruppo > 0])),
                         function(g) scrivi(which(gruppo == g)))
    traccia <- rbind(traccia, data.frame(
      Passo = i,
      Coppia = paste(nomi[b], nomi[a], sep = "–"),
      Peso = fmt_d(w[a, b], 2),
      Esito = esito,
      Gruppi = paste(gruppi_ora, collapse = " ")
    ))
  }
  # Gruppi finali con più di un membro, nell'ordine in cui sono nati
  finali <- lapply(sort(unique(gruppo[gruppo > 0])),
                   function(g) which(gruppo == g))
  list(traccia = traccia, gruppi = finali)
}
```

``` r

risultato <- traccia_fusione(w_toy)
knitr::kable(risultato$traccia, align = "rlrll",
             caption = "Traccia della formazione dei gruppi, arco per arco")
```

| Passo | Coppia | Peso | Esito | Gruppi |
|---:|:---|---:|:---|:---|
| 1 | A–B | 2,90 | nuovo gruppo {A, B} | {A, B} |
| 2 | C–D | 2,51 | nuovo gruppo {C, D} | {A, B} {C, D} |
| 3 | B–E | 1,87 | aggiunta di E: {A, B, E} | {A, B, E} {C, D} |
| 4 | A–C | 1,47 | unione di {C, D} e {A, B, E}: {A, B, C, D, E} | {A, B, C, D, E} |
| 5 | C–E | 1,37 | già nello stesso gruppo: nessun cambiamento | {A, B, C, D, E} |
| 6 | D–E | 1,34 | già nello stesso gruppo: nessun cambiamento | {A, B, C, D, E} |
| 7 | D–F | 1,33 | rifiutata l’unione di {F} e {A, B, C, D, E}: mancano F–A, F–B, F–C, F–E | {A, B, C, D, E} |
| 8 | A–D | 1,19 | già nello stesso gruppo: nessun cambiamento | {A, B, C, D, E} |
| 9 | B–D | 1,14 | già nello stesso gruppo: nessun cambiamento | {A, B, C, D, E} |
| 10 | A–E | 1,12 | già nello stesso gruppo: nessun cambiamento | {A, B, C, D, E} |
| 11 | B–C | 1,09 | già nello stesso gruppo: nessun cambiamento | {A, B, C, D, E} |

Traccia della formazione dei gruppi, arco per arco {.table}

La traccia mostra tutti i casi previsti dalle regole:

- ai passi 1 e 2 nascono due gruppi, {A, B} e {C, D};
- al passo 3 la categoria libera E si aggiunge a {A, B}, perché è
  collegata sia ad A sia a B;
- al passo 4 l’arco A–C porta a confrontare {A, B, E} e {C, D}: tutte le
  sei coppie tra i due gruppi sono collegate, e i gruppi si uniscono;
- gli archi successivi tra membri dello stesso gruppo non cambiano
  nulla;
- l’arco D–F propone di aggiungere F al gruppo di cinque categorie, ma F
  non è collegata ad A, B, C ed E: l’unione è rifiutata e F resta da
  sola.

Il risultato della funzione didattica coincide con quello di
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md):

``` r

seg_toy <- moneca_fast2(toy)
seg_toy$segment.list[[2]]
#> [[1]]
#> [1] 1 2 3 4 5
identical(risultato$gruppi, seg_toy$segment.list[[2]])
#> [1] TRUE
```

Nell’elemento `segment.list[[2]]` compaiono solo i gruppi con più di un
membro: la categoria F, rimasta da sola, non vi figura.

### 2.6 Perché il controllo delle coppie equivale alle cliques

Un gruppo in cui tutte le coppie sono collegate è, per definizione, una
*clique* della rete. Le regole del paragrafo precedente garantiscono che
ogni gruppo sia una clique: un gruppo nasce da una coppia collegata e
cresce solo se tutte le nuove coppie sono collegate.

[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
decide se unire due gruppi controllando se l’insieme risultante è
contenuto in una delle cliques della rete. Un insieme è contenuto in una
clique esattamente quando tutte le sue coppie sono collegate. Poiché le
coppie interne a ciascuno dei due gruppi sono già collegate, basta
controllare le coppie tra i due gruppi. È ciò che fa
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md).

La differenza è nel costo. Elencare tutte le cliques di una rete
richiede un tempo e una memoria che crescono in modo esplosivo quando la
rete è densa, cioè quando molte coppie sono collegate. Controllare le
coppie tra due gruppi richiede invece al più (dimensione del primo
gruppo) × (dimensione del secondo) confronti.

Sull’esempio
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) è
rapida, e i due risultati coincidono:

``` r

# moneca() stampa una barra di avanzamento: la si nasconde
invisible(capture.output(seg_rif <- moneca(toy)))
identical(seg_rif$segment.list, seg_toy$segment.list)
#> [1] TRUE
identical(seg_rif$mat.list, seg_toy$mat.list)
#> [1] TRUE
```

### 2.7 I livelli successivi

Terminato un livello, la tabella di mobilità si aggrega per gruppi: si
sommano le righe e le colonne delle categorie che appartengono allo
stesso gruppo. Ogni categoria rimasta da sola resta un’unità a sé. Sulla
tabella aggregata si ripetono i passi precedenti (pesi, rete, archi,
formazione dei gruppi).

``` r

# Composizione delle unità del livello 2: gruppi con più membri, poi le
# categorie rimaste da sole
unita_toy <- c(seg_toy$segment.list[[2]],
               as.list(setdiff(1:6, unlist(seg_toy$segment.list[[2]]))))
knitr::kable(seg_toy$mat.list[[2]], caption = paste0(
  "Tabella aggregata dopo il primo livello (",
  paste0(seq_along(unita_toy), " = {",
         sapply(unita_toy, function(u) paste(nomi[u], collapse = ", ")), "}",
         collapse = ", "), ")"))
```

|     |   1 |   2 |   7 |
|:----|----:|----:|----:|
| 1   | 626 |  21 | 647 |
| 2   |  20 |  50 |  70 |
| 7   | 646 |  71 | 717 |

Tabella aggregata dopo il primo livello (1 = {A, B, C, D, E}, 2 = {F})
{.table}

Le tabelle di ogni livello sono in `mat.list`; le righe sono numerate e
l’ultima contiene i totali. Nell’esempio, al livello successivo le due
unità si uniscono: `segment.list[[3]]` contiene 1 gruppo con le
categorie A, B, C, D, E, F.

## 3. I dati: mobilità tra professioni in Lombardia

### 3.1 Definizione

Il pacchetto include una tabella di mobilità tra professioni costruita
da dati amministrativi.

- **Fonte.** Comunicazioni Obbligatorie (COB), elaborate dalla pipeline
  `data_pipeline` e pubblicate nel data lake
  (`out_residence.profession_matrix_8day`); dati stabilizzati al 30
  giugno
  2026. 
- **Perimetro.** Lavoratori residenti in Lombardia; la sede di lavoro
  può essere fuori regione.
- **Periodo.** Rapporti terminati dal 30 giugno 2016; transizioni
  osservate tra il 30 giugno 2016 e il 20 giugno 2026 (il 2016 e il 2026
  sono parziali).
- **Episodio di lavoro.** I rapporti di lavoro sono ricomposti in
  episodi: rapporti con lo stesso datore, oppure separati da pause fino
  a 8 giorni, formano un unico episodio, che prende la professione del
  primo rapporto. Prima dell’unione le qualifiche sono armonizzate:
  entro lo stesso datore si usa la qualifica più frequente; le
  oscillazioni A → B → A entro 90 giorni sono riportate ad A.
- **Transizione.** Passaggio da un episodio di lavoro al successivo
  della stessa persona. L’origine è la professione dell’episodio che
  termina, la destinazione quella dell’episodio successivo. Si contano
  solo le transizioni chiuse. L’unità è la transizione, non la persona:
  una persona può contare più volte.
- **Intervallo di più di 8 giorni.** Sono incluse solo le transizioni
  con più di 8 giorni tra la fine di un episodio e l’inizio del
  successivo; i passaggi diretti da lavoro a lavoro sono esclusi.
- **Classificazione.** Classificazione ISTAT delle professioni a 3
  cifre. Sono escluse le 3 professioni delle forze armate.
- **Filtri.** Nessun filtro su età, sesso o tipo di contratto.

Lo script di estrazione, con i riferimenti al codice della pipeline, è
`data-raw/profession_matrix_lombardia.R` nel repository del pacchetto.

### 3.2 Numeri principali

``` r

mx <- readRDS(system.file("extdata", "profession_matrix_lombardia.rds",
                          package = "moneca"))
dim(mx)
#> [1] 128 128

n_prof <- nrow(mx) - 1                   # l'ultima riga contiene i totali
nucleo <- mx[1:n_prof, 1:n_prof]         # tabella senza i totali
professioni <- rownames(nucleo)
totale <- sum(nucleo)
quota_diag <- sum(diag(nucleo)) / totale

# Numero di professioni e di gruppi mostrati nel testo e nei grafici
n_prime <- 10        # professioni nel calcolo della concentrazione
n_grafico <- 20      # professioni nel grafico delle uscite
n_principali <- 8    # gruppi principali analizzati nel paragrafo 6

# Etichette abbreviate per tabelle e grafici
abbrevia <- function(x, n = 45) {
  ifelse(nchar(x) > n, paste0(substr(x, 1, n - 3), "..."), x)
}
```

La tabella ha 127 professioni, più la riga e la colonna dei totali.
Contiene 7.718.721 transizioni. La quota sulla diagonale, cioè le
transizioni in cui la persona torna a lavorare nella stessa professione,
è 51,1%. Le restanti 3.775.241 transizioni sono cambi di professione.

Le transizioni sono distribuite in modo molto disuguale tra le
professioni: la quota delle transizioni in uscita dalle prime 10
professioni è 50,5%; la mediana per professione è di 16.395 transizioni
in uscita.

``` r

uscite <- rowSums(nucleo)
prime20 <- order(uscite, decreasing = TRUE)[1:n_grafico]
uscite_df <- data.frame(
  professione = rep(abbrevia(professioni[prime20], 55), 2),
  tipo = rep(c("Stessa professione", "Altra professione"), each = n_grafico),
  n = c(diag(nucleo)[prime20], uscite[prime20] - diag(nucleo)[prime20])
)
uscite_df$professione <- factor(uscite_df$professione,
                                levels = rev(abbrevia(professioni[prime20], 55)))
uscite_df$tipo <- factor(uscite_df$tipo,
                         levels = c("Altra professione", "Stessa professione"))

ggplot(uscite_df, aes(x = n / 1000, y = professione, fill = tipo)) +
  geom_col(width = 0.75, colour = "white", linewidth = 0.2) +
  scale_fill_manual(values = c("Stessa professione" = okabe_ito[5],
                               "Altra professione" = okabe_ito[1]),
                    breaks = c("Stessa professione", "Altra professione"),
                    name = NULL) +
  scale_x_continuous(labels = function(x) fmt_n(x),
                     expand = expansion(mult = c(0, 0.03))) +
  labs(x = "Transizioni in uscita (migliaia)", y = NULL,
       title = "Transizioni in uscita per professione di origine") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.major.y = element_blank())
```

![Le 20 professioni con più transizioni in uscita, distinte tra ritorno
nella stessa professione e cambio di
professione.](figures/fast2-uscite-1.png)

Le 20 professioni con più transizioni in uscita, distinte tra ritorno
nella stessa professione e cambio di professione.

## 4. Esecuzione

``` r

tempo <- system.time(seg <- moneca_fast2(mx))
seg
#> 
#> ================================================================================
#>                         moneca MOBILITY ANALYSIS RESULTS                        
#> ================================================================================
#> 
#> OVERALL MOBILITY PATTERNS
#> -------------------------------------------------------------------------------
#> Overall Population Mobility Rate:                    48.9%
#> Average Mobility Concentration (all levels):         73.1%
#> 
#> HIERARCHICAL SEGMENTATION ANALYSIS
#> -------------------------------------------------------------------------------
#> 
#> Internal Mobility Within Segments (%):
#> Level 1 Level 2 Level 3 Level 4 
#>    51.1    62.1    71.0    76.3 
#> 
#> Mobility Concentration in Significant Pathways by Level (%):
#> Level 1 Level 2 Level 3 Level 4 
#>    73.9    71.3    71.0    76.3 
#> 
#> Network Structure by Level:
#>                                    Level 1      Level 2      Level 3      Level 4 
#> -------------------------------------------------------------------------------
#> Active Segments/Classes:               127           24           10            7 
#> Significant Edges:                    3375           49            0            0 
#> Network Density:                     0.211        0.089        0.000        0.000 
#> Isolated Segments:                       0            5           10            7 
#> 
#> DETAILED WEIGHTED DEGREE DISTRIBUTIONS (STRENGTH)
#> -------------------------------------------------------------------------------
#> 
#> Total Weighted Connections (Strength In + Out):
#>          Min    Q1 Median   Mean     Q3     Max
#> Level 1 5.79 77.77 171.74 230.59 282.91 2136.07
#> Level 2 0.00  1.85   4.81   9.18  10.47   39.93
#> Level 3 0.00  0.00   0.00   0.00   0.00    0.00
#> Level 4 0.00  0.00   0.00   0.00   0.00    0.00
#> 
#> Outward Mobility Strength (Weighted Out-Degree):
#>          Min    Q1 Median   Mean     Q3     Max
#> Level 1 3.48 41.65  86.37 115.30 142.71 1447.15
#> Level 2 0.00  0.00   2.98   4.59   5.14   20.46
#> Level 3 0.00  0.00   0.00   0.00   0.00    0.00
#> Level 4 0.00  0.00   0.00   0.00   0.00    0.00
#> 
#> Inward Mobility Strength (Weighted In-Degree):
#>          Min    Q1 Median   Mean     Q3     Max
#> Level 1 2.31 39.16  83.71 115.30 137.90 1244.55
#> Level 2 0.00  1.06   2.16   4.59   5.33   19.47
#> Level 3 0.00  0.00   0.00   0.00   0.00    0.00
#> Level 4 0.00  0.00   0.00   0.00   0.00    0.00
#> 
#> Edge Weight Distribution (Relative Risk Values):
#>          Min   Q1 Median Mean   Q3     Max
#> Level 1 1.00 1.35   1.89 4.34 3.20 1244.55
#> Level 2 1.01 1.21   1.52 2.25 2.35    9.12
#> Level 3   NA   NA     NA  NaN   NA      NA
#> Level 4   NA   NA     NA  NaN   NA      NA
#> 
#> ================================================================================
```

Con le impostazioni predefinite (`segment.levels = 3`, `cut.off = 1`,
`small.cell.reduction = 0`) l’esecuzione ha richiesto 0,008 secondi.

La vignetta non esegue
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
su questa tabella. Due verifiche fatte fuori dalla vignetta, su un
computer portatile, danno questi risultati:

- [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  con le impostazioni predefinite (`use_maximal_cliques = FALSE`, cioè
  con l’elenco completo delle cliques) supera 6 GB di memoria in pochi
  secondi e non termina; in una misura successiva, con moneca 1.9.0 e un
  limite di 32 GB,
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  e
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  superano il limite dopo circa 33 secondi;
- `moneca(use_maximal_cliques = TRUE)`, che elenca solo le cliques
  massimali, termina in circa 30 secondi e restituisce gli stessi
  `segment.list` e `mat.list` di
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md).

Il motivo del costo è la densità della rete: al primo livello sono
collegate 2.947 coppie di professioni su 8.001 (36,8%).

### 4.0 Quale funzione usare sulle tabelle reali

[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) e
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
elencano, a ogni livello, le cliques della rete dei pesi sopra la
soglia. Il numero di cliques cresce in modo esplosivo con la densità
della rete, e le tabelle di mobilità reali producono reti dense: le due
funzioni sono quindi praticabili solo su tabelle piccole. Le misure
fatte sulle tabelle in `inst/extdata` (impostazioni predefinite, limite
di memoria di 32 GB), con moneca 1.9.0 per
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) e
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
e con moneca 1.9.2 per
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md),
danno questi risultati:

- professioni (`profession_matrix_lombardia.rds`, 127 categorie):
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  e
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  superano il limite dopo circa 33 secondi;
- gruppi ATECO (`sector_matrix_lombardia.rds`, 286 categorie):
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  e
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  superano il limite dopo circa 50 secondi, mentre
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  termina in circa 13 millisecondi sulla matrice densa e in 4
  millisecondi su quella sparsa, con un picco di circa 0,26 GB;
- divisione ATECO × professione
  (`sector_profession_matrix_lombardia.rds`, 7.967 categorie):
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  supera il limite già sulla sottomatrice delle 50 categorie maggiori,
  `moneca_fast(use.sparse = TRUE)` su quella delle 100 maggiori e sulla
  matrice completa;
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  segmenta la matrice completa in forma sparsa in circa 0,22 secondi con
  un picco di 0,32 GB (in forma densa circa 2,6 secondi e 2,1 GB). Il
  percorso sparso è più veloce di quello denso su tutte le sottomatrici
  misurate da 250 categorie in su.

Per le tabelle reali con più di qualche decina di categorie si usa
quindi
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md).
Dalla versione 1.9.0 accetta anche una matrice sparsa del pacchetto
Matrix (`dgCMatrix`), con memoria proporzionale al numero di celle non
nulle; il codice seguente non è eseguito nella vignetta:

``` r

mx_grande <- readRDS(system.file("extdata",
                                 "sector_profession_matrix_lombardia.rds",
                                 package = "moneca"))
seg_grande <- moneca_fast2(mx_grande, segment.levels = 3)
```

### 4.1 Come leggere il risultato

L’oggetto restituito contiene due elementi principali.

- `segment.list` ha un elemento per livello. Il primo elenca le singole
  professioni; dal secondo in poi elenca **solo i gruppi con più di un
  membro**, ciascuno come vettore dei numeri di riga delle professioni.
- `mat.list` contiene la tabella di mobilità di ogni livello. Le righe
  sono le **unità** del livello: i gruppi con più membri e le unità
  rimaste da sole, più la riga dei totali.

Il numero di unità può quindi superare il numero di gruppi elencati in
`segment.list`.

``` r

livelli <- data.frame(
  Livello = seq_along(seg$segment.list),
  Unita = sapply(seg$mat.list[seq_along(seg$segment.list)], nrow) - 1,
  Gruppi_con_piu_membri = c(NA, lengths(seg$segment.list)[-1]),
  Professioni_nei_gruppi = c(NA, sapply(seg$segment.list[-1],
                                        function(s) length(unlist(s))))
)
knitr::kable(
  livelli,
  col.names = c("Livello", "Unità", "Gruppi con più membri",
                "Professioni coperte dai gruppi"),
  caption = "Unità e gruppi per livello"
)
```

| Livello | Unità | Gruppi con più membri | Professioni coperte dai gruppi |
|--------:|------:|----------------------:|-------------------------------:|
|       1 |   127 |                       |                                |
|       2 |    24 |                    23 |                            126 |
|       3 |    10 |                     7 |                            113 |
|       4 |     7 |                     3 |                             97 |

Unità e gruppi per livello {.table}

Al livello 2 le 127 professioni formano 23 gruppi con più membri, che
coprono 126 professioni; 1 professione resta da sola (Personale non
qualificato nei servizi di istruzione e sanitari). Le unità del livello
2 sono quindi 24. Ai livelli superiori un’unità rimasta da sola può
essere un gruppo formato in un livello precedente: per esempio, le 10
unità del livello 3 comprendono 7 gruppi nuovi e 3 unità del livello 2
che non si sono unite ad altre.

## 5. Risultati d’insieme

### 5.1 Dimensione dei gruppi

``` r

dim_gruppi <- do.call(rbind, lapply(2:length(seg$segment.list), function(k) {
  n <- lengths(seg$segment.list[[k]])
  data.frame(Livello = k, Gruppi = length(n), Minimo = min(n),
             Mediana = median(n), Massimo = max(n))
}))
knitr::kable(dim_gruppi,
             caption = "Numero di professioni per gruppo (solo gruppi con più membri)")
```

| Livello | Gruppi | Minimo | Mediana | Massimo |
|--------:|-------:|-------:|--------:|--------:|
|       2 |     23 |      2 |       4 |      21 |
|       3 |      7 |      7 |       8 |      41 |
|       4 |      3 |      8 |      41 |      48 |

Numero di professioni per gruppo (solo gruppi con più membri) {.table}

### 5.2 Indicatori di qualità

[`segment.quality()`](https://gmontaletti.github.io/MONECA/reference/segment.quality.md)
restituisce una riga per professione e, per ogni livello *k*, un blocco
di colonne con prefisso `k:`. Al livello 2 se ne usano due:

- `2: within.mobility`: transizioni con origine e destinazione nel
  gruppo, diagonale inclusa, divise per la media tra le transizioni in
  uscita e in entrata del gruppo. Indica quanto il gruppo è chiuso.
- `2: share.of.mobility`: media tra transizioni in uscita e in entrata
  del gruppo, divisa per il totale delle transizioni. Indica il peso del
  gruppo.

Le colonne `Density` e `Max.path` sono calcolate su una rete diversa da
quella usata per formare i gruppi (la funzione la costruisce con
`small.cell.reduction = 5`): per questo non sono riportate. Nella rete
usata da
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
ogni gruppo ha, per costruzione, tutte le coppie collegate.

``` r

q <- segment.quality(seg)
q2 <- q[!is.na(q[["2: Segment"]]), c("2: Segment", "2: Nodes",
                                     "2: within.mobility",
                                     "2: share.of.mobility")]
q2 <- q2[!duplicated(q2[["2: Segment"]]), ]
q2 <- q2[order(q2[["2: share.of.mobility"]], decreasing = TRUE), ]
```

Tra i 23 gruppi del livello 2, la mobilità interna (`within.mobility`)
va da 36,6% a 86,3%, con mediana 57,3%. La tabella completa è nel
paragrafo 6.1.

### 5.3 La rete al livello 2

``` r

set.seed(2026)
p_rete <- plot_moneca_ggraph(seg, level = 2, show_labels = FALSE,
                             title = "Professioni e gruppi al livello 2")
# plot_moneca_ggraph() non ha un argomento per omettere le etichette dei
# gruppi (show_labels riguarda le singole professioni). Con molti gruppi le
# etichette si sovrappongono: si tolgono dal grafico i livelli di testo,
# riconosciuti dalla classe del geom (testo semplice o ggrepel). Il controllo
# ferma la compilazione se nessun livello è stato tolto, per esempio dopo un
# cambiamento interno della funzione.
di_testo <- vapply(
  p_rete$layers,
  function(l) inherits(l$geom, c("GeomText", "GeomLabel",
                                 "GeomTextRepel", "GeomLabelRepel")),
  logical(1)
)
stopifnot(sum(di_testo) >= 1)
p_rete$layers <- p_rete$layers[!di_testo]
p_rete
```

![Rete delle professioni al livello 2. Ogni punto è una professione, con
dimensione proporzionale alle transizioni; le aree colorate racchiudono
i gruppi con almeno tre professioni; i gruppi di due professioni non
hanno un'area.](figures/fast2-rete-livello2-1.png)

Rete delle professioni al livello 2. Ogni punto è una professione, con
dimensione proporzionale alle transizioni; le aree colorate racchiudono
i gruppi con almeno tre professioni; i gruppi di due professioni non
hanno un’area.

Il grafico mostra la forma generale della rete: un nucleo denso di
professioni collegate tra loro e alcuni gruppi più periferici. Con 23
gruppi i colori non bastano a distinguerli; per la composizione si
rimanda alle tabelle del paragrafo 6.

### 5.4 Il dendrogramma

``` r

# Copia del risultato con i nomi delle professioni abbreviati
seg_breve <- seg
nomi_brevi <- c(abbrevia(professioni, 40), "Total")
dimnames(seg_breve$mat.list[[1]]) <- list(nomi_brevi, nomi_brevi)

plot_moneca_dendrogram(seg_breve, label_size_leaf = 2.2)
```

![Dendrogramma dei gruppi. In basso le professioni (L1), in alto i
livelli di aggregazione (L2-L4). I colori indicano l'unità del livello
più alto a cui appartiene ogni
professione.](figures/fast2-dendrogramma-1.png)

Dendrogramma dei gruppi. In basso le professioni (L1), in alto i livelli
di aggregazione (L2-L4). I colori indicano l’unità del livello più alto
a cui appartiene ogni professione.

Le linee orizzontali a ogni livello uniscono le unità che formano un
gruppo. Una linea verticale che attraversa un livello senza unirsi ad
altre indica un’unità rimasta da sola a quel livello.

## 6. I gruppi principali al livello 2

### 6.1 Criterio di scelta

I gruppi sono ordinati per volume di transizioni, definito come media
tra transizioni in uscita e in entrata (la stessa misura di
`share.of.mobility`). Si analizzano i primi 8 gruppi per volume. Ogni
gruppo è indicato con un codice G*k*, dove *k* è la sua posizione in
`segment.list[[2]]`, e con il nome della professione che ha più
transizioni in uscita. Le etichette automatiche di
[`moneca_segments()`](https://gmontaletti.github.io/MONECA/reference/moneca_segments.md)
usano un altro criterio: la professione con la somma più alta dei
rapporti osservati/attesi (non inferiori a 1) verso e dagli altri membri
del gruppo, cioè la più centrale nella rete del gruppo, che non è
necessariamente quella con più transizioni. Qui si preferisce il volume,
che corrisponde alle righe più consistenti delle tabelle.

Per ogni gruppo si calcolano:

- **uscita** ed **entrata**: transizioni con origine (destinazione) in
  una professione del gruppo;
- **quota interna**: `within.mobility` di
  [`segment.quality()`](https://gmontaletti.github.io/MONECA/reference/segment.quality.md)
  (diagonale inclusa, sulla media tra uscita ed entrata);
- **quota interna dei cambi**: tra le transizioni in uscita verso
  un’altra professione, quota che resta nel gruppo (diagonale esclusa);
  misura quanto i cambi di professione restano nel gruppo;
- **rapporto osservati/attesi medio interno**: media del rapporto
  osservati/attesi sulle coppie di professioni distinte del gruppo,
  nelle due direzioni (dalla tabella del livello 1);
- **gruppi più vicini**: le due unità del livello 2 con il rapporto
  osservati/attesi più alto rispetto al gruppo, come media delle due
  direzioni (dalla tabella aggregata `mat.list[[2]]`).

``` r

m2 <- seg$mat.list[[2]]
n_unita2 <- nrow(m2) - 1

# Nome di ogni unità del livello 2: codice e professione con più uscite
rappresentante <- sapply(s2, function(i) i[which.max(uscite[i])])
nomi_unita2 <- c(paste0("G", seq_along(s2), ": ",
                        abbrevia(professioni[rappresentante], 40)),
                 abbrevia(professioni[sole_l2], 40))

# Controllo: le righe di mat.list[[2]] seguono l'ordine di segment.list[[2]]
stopifnot(all(sapply(seq_along(s2), function(k) {
  m2[k, k] == sum(nucleo[s2[[k]], s2[[k]]])
})))

# Rapporti osservati/attesi al livello 1 e al livello 2
oa1 <- weight.matrix(mx, cut.off = 0, symmetric = FALSE)
oa2 <- weight.matrix(m2, cut.off = 0, symmetric = FALSE)
oa2_media <- (oa2 + t(oa2)) / 2
dimnames(oa2_media) <- list(nomi_unita2, nomi_unita2)

indicatori <- do.call(rbind, lapply(seq_along(s2), function(k) {
  i <- s2[[k]]
  uscita <- sum(nucleo[i, ])
  entrata <- sum(nucleo[, i])
  interna <- sum(nucleo[i, i])
  diagonale <- sum(diag(nucleo)[i])
  vicini <- sort(oa2_media[k, ], decreasing = TRUE)[1:2]
  data.frame(
    k = k,
    gruppo = nomi_unita2[k],
    professioni = length(i),
    uscita = uscita,
    entrata = entrata,
    volume = (uscita + entrata) / 2,
    quota_interna = interna / ((uscita + entrata) / 2),
    quota_cambi = (interna - diagonale) / (uscita - diagonale),
    oa_interno = mean(oa1[i, i], na.rm = TRUE),
    vicino_1 = names(vicini)[1], oa_vicino_1 = vicini[[1]],
    vicino_2 = names(vicini)[2], oa_vicino_2 = vicini[[2]]
  )
}))

# Coerenza con segment.quality()
stopifnot(isTRUE(all.equal(
  round(indicatori$quota_interna, 3),
  q2[["2: within.mobility"]][match(indicatori$k, q2[["2: Segment"]])]
)))

indicatori <- indicatori[order(indicatori$volume, decreasing = TRUE), ]
principali <- indicatori[seq_len(n_principali), ]
```

Nel complesso, i primi 8 gruppi comprendono 57 professioni; la loro
quota del volume totale di transizioni è 69,5%.

``` r

knitr::kable(
  data.frame(
    Gruppo = indicatori$gruppo,
    Professioni = indicatori$professioni,
    Volume = fmt_n(indicatori$volume),
    `Quota interna` = fmt_p(indicatori$quota_interna),
    `Quota interna dei cambi` = fmt_p(indicatori$quota_cambi),
    check.names = FALSE
  ),
  align = "lrrrr",
  caption = "Tutti i gruppi del livello 2, ordinati per volume"
)
```

| Gruppo | Professioni | Volume | Quota interna | Quota interna dei cambi |
|:---|---:|---:|---:|---:|
| G6: Personale non qualificato addetto all… | 21 | 1.337.760 | 60,1% | 38,0% |
| G23: Esercenti ed addetti nelle attività d… | 2 | 953.810 | 66,6% | 0,1% |
| G21: Personale non qualificato nei servizi… | 3 | 592.696 | 51,5% | 19,1% |
| G22: Addetti alle vendite | 2 | 557.166 | 51,6% | 0,3% |
| G7: Addetti all’accoglienza e all’informa… | 15 | 522.259 | 48,9% | 26,9% |
| G18: Docenti di scuola primaria, pre-prima… | 4 | 491.994 | 86,3% | 59,3% |
| G20: Specialisti in discipline artistico-e… | 6 | 488.947 | 85,1% | 27,7% |
| G15: Professioni qualificate nei servizi p… | 4 | 418.315 | 70,0% | 24,8% |
| G11: Addetti alla segreteria e agli affari… | 5 | 403.804 | 51,3% | 18,8% |
| G2: Personale non qualificato delle costr… | 7 | 379.162 | 71,4% | 42,7% |
| G12: Operai addetti a macchine confezionat… | 9 | 354.041 | 45,4% | 17,7% |
| G5: Personale non qualificato nell’agrico… | 7 | 262.742 | 71,2% | 20,7% |
| G19: Personale non qualificato addetto ai … | 3 | 168.734 | 53,5% | 8,8% |
| G9: Operatori della cura estetica | 4 | 163.782 | 64,1% | 13,5% |
| G10: Conduttori di veicoli a motore e a tr… | 3 | 163.766 | 61,5% | 0,7% |
| G17: Professioni qualificate nei servizi r… | 3 | 128.390 | 61,8% | 11,2% |
| G8: Tecnici in campo ingegneristico | 5 | 81.367 | 36,6% | 6,2% |
| G3: Ricercatori e tecnici laureati nell’u… | 10 | 64.080 | 54,5% | 18,2% |
| G16: Artigiani ed operai specializzati del… | 3 | 52.974 | 40,9% | 1,8% |
| G1: Ingegneri e professioni assimilate | 4 | 25.946 | 37,7% | 1,6% |
| G14: Conduttori di macchine agricole | 2 | 13.910 | 71,9% | 1,0% |
| G13: Marinai di coperta e operai assimilati | 2 | 8.014 | 57,3% | 1,7% |
| G4: Dirigenti di organizzazioni di intere… | 2 | 479 | 42,0% | 0,4% |

Tutti i gruppi del livello 2, ordinati per volume {.table}

### 6.2 Dimensione e chiusura dei gruppi principali

``` r

etichette <- factor(principali$gruppo, levels = rev(principali$gruppo))
pannelli <- rbind(
  data.frame(gruppo = etichette, misura = "Volume (migliaia di transizioni)",
             valore = principali$volume / 1000,
             testo = fmt_n(principali$volume / 1000)),
  data.frame(gruppo = etichette, misura = "Quota interna (%)",
             valore = 100 * principali$quota_interna,
             testo = fmt_d(100 * principali$quota_interna)),
  data.frame(gruppo = etichette, misura = "Quota interna dei cambi (%)",
             valore = 100 * principali$quota_cambi,
             testo = fmt_d(100 * principali$quota_cambi))
)
pannelli$misura <- factor(pannelli$misura, levels = unique(pannelli$misura))

ggplot(pannelli, aes(x = valore, y = gruppo)) +
  geom_col(fill = okabe_ito[5], width = 0.7) +
  geom_text(aes(label = testo), hjust = -0.15, size = 3) +
  facet_wrap(~misura, scales = "free_x") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.3))) +
  labs(x = NULL, y = NULL) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.x = element_blank(),
        strip.text = element_text(face = "bold"))
```

![Gruppi principali: volume di transizioni e quote
interne.](figures/fast2-grafico-principali-1.png)

Gruppi principali: volume di transizioni e quote interne.

Nei gruppi G23 e G22 la quota interna dei cambi è inferiore all’1%: la
quota interna deriva quasi solo dalla diagonale, cioè dai ritorni nella
stessa professione. La quota delle transizioni in uscita dovuta alla
professione principale è 99,95% in G23 e 99,46% in G22.

### 6.3 Relazioni tra i gruppi principali

``` r

sel <- principali$k
mappa <- oa2_media[sel, sel]
mappa_df <- data.frame(
  da = factor(rep(rownames(mappa), times = length(sel)),
              levels = rev(rownames(mappa))),
  a = factor(rep(colnames(mappa), each = length(sel)),
             levels = colnames(mappa)),
  valore = as.vector(mappa)
)
mappa_df$testo <- ifelse(is.na(mappa_df$valore), "", fmt_d(mappa_df$valore, 2))

ggplot(mappa_df, aes(x = a, y = da, fill = valore)) +
  geom_tile(colour = "white", linewidth = 0.6) +
  geom_text(aes(label = testo,
                colour = ifelse(!is.na(valore) & valore > 0.6 * max(valore, na.rm = TRUE),
                                "scuro", "chiaro")),
            size = 3, show.legend = FALSE) +
  scale_colour_manual(values = c(scuro = "black", chiaro = "white")) +
  scale_fill_viridis_c(name = "Osservati /\nattesi", na.value = "grey90",
                       labels = function(x) fmt_d(x, 2)) +
  scale_x_discrete(labels = function(x) sub(":.*", "", x)) +
  labs(x = NULL, y = NULL) +
  coord_equal() +
  theme_minimal(base_size = 10) +
  theme(panel.grid = element_blank())
```

![Rapporto osservati/attesi tra i gruppi principali (media delle due
direzioni). Valori superiori a 1 indicano flussi più frequenti
dell'atteso.](figures/fast2-mappa-calore-1.png)

Rapporto osservati/attesi tra i gruppi principali (media delle due
direzioni). Valori superiori a 1 indicano flussi più frequenti
dell’atteso.

Nella mappa le colonne riportano solo il codice del gruppo; le righe il
codice e il nome. La diagonale è vuota perché il rapporto di un gruppo
con se stesso non è usato per formare la rete.

### 6.4 Composizione e lettura dei gruppi

Per ogni gruppo principale la tabella elenca tutte le professioni del
gruppo, con le transizioni in uscita e la quota di queste che resta nel
gruppo (diagonale inclusa). La breve nota iniziale descrive la
composizione riassumendo i nomi delle professioni in tabella.

``` r

for (r in seq_len(nrow(principali))) {
  g <- principali[r, ]
  i <- s2[[g$k]]
  i <- i[order(uscite[i], decreasing = TRUE)]
  cat("\n\n### G", g$k, ": ", professioni[rappresentante[g$k]], "\n\n",
      sep = "")

  nota <- note[professioni[rappresentante[g$k]]]
  if (!is.na(nota)) cat(nota, "")
  cat(sprintf(paste0(
    "Comprende %d professioni, con %s transizioni in uscita e %s in entrata; ",
    "la quota delle uscite dovuta alla professione principale è %s. ",
    "La quota interna è %s; tra i cambi di professione in uscita, la quota ",
    "che resta nel gruppo è %s. Tra le professioni del gruppo le transizioni sono in media ",
    "%s volte quelle attese. Le unità più vicine sono %s (rapporto %s) e %s ",
    "(rapporto %s).\n\n"),
    g$professioni, fmt_n(g$uscita), fmt_n(g$entrata),
    fmt_p(quota_principale(g$k), 2),
    fmt_p(g$quota_interna), fmt_p(g$quota_cambi), fmt_d(g$oa_interno, 2),
    g$vicino_1, fmt_d(g$oa_vicino_1, 2), g$vicino_2, fmt_d(g$oa_vicino_2, 2)
  ))

  tab <- data.frame(
    Professione = professioni[i],
    `Transizioni in uscita` = fmt_n(uscite[i]),
    `Verso il gruppo` = fmt_p(rowSums(nucleo[i, i, drop = FALSE]) / uscite[i]),
    check.names = FALSE
  )
  print(knitr::kable(tab, align = "lrr", row.names = FALSE))
}
```

#### G6: Personale non qualificato addetto allo spostamento e alla consegna merci

Il gruppo riunisce professioni operaie della manifattura (lavorazioni
metalliche, del legno, del vetro e della ceramica, stampa), della
manutenzione e delle rifiniture edili, la logistica e alcune professioni
non qualificate. Comprende 21 professioni, con 1.341.568 transizioni in
uscita e 1.333.951 in entrata; la quota delle uscite dovuta alla
professione principale è 34,82%. La quota interna è 60,1%; tra i cambi
di professione in uscita, la quota che resta nel gruppo è 38,0%. Tra le
professioni del gruppo le transizioni sono in media 2,89 volte quelle
attese. Le unità più vicine sono G12: Operai addetti a macchine
confezionat… (rapporto 1,61) e G10: Conduttori di veicoli a motore e a
tr… (rapporto 1,00).

| Professione | Transizioni in uscita | Verso il gruppo |
|:---|---:|---:|
| Personale non qualificato addetto allo spostamento e alla consegna merci | 467.152 | 53,6% |
| Personale non qualificato nella manifattura | 204.387 | 61,3% |
| Addetti alla gestione amministrativa della logistica | 187.317 | 53,9% |
| Fonditori, saldatori, lattonieri, calderai, montatori di carpenteria metallica e professioni assimilate | 97.154 | 73,1% |
| Artigiani ed operai specializzati addetti alle rifiniture delle costruzioni | 93.396 | 67,4% |
| Meccanici artigianali, montatori, riparatori e manutentori di macchine fisse e mobili (esclusi gli addetti alle linee di montaggio industriale) | 76.162 | 69,9% |
| Artigiani e operai specializzati dell’installazione e della manutenzione di attrezzature elettriche ed elettroniche | 48.717 | 65,8% |
| Fabbri ferrai costruttori di utensili ed assimilati | 47.485 | 67,6% |
| Operai addetti a macchine automatiche e semiautomatiche per lavorazioni metalliche e per prodotti minerali | 38.429 | 65,7% |
| Attrezzisti, operai e artigiani del trattamento del legno ed assimilati | 23.158 | 67,9% |
| Operatori di impianti per la trasformazione e lavorazione a caldo dei metalli | 13.541 | 64,5% |
| Conduttori di macchinari per tipografia e stampa su carta e cartone | 10.175 | 59,5% |
| Artigiani ed operai specializzati della meccanica di precisione su metalli e materiali assimilati | 7.582 | 61,5% |
| Artigiani ed operai specializzati delle attività poligrafiche | 6.786 | 53,3% |
| Personale non qualificato di ufficio | 4.823 | 44,9% |
| Artigiani delle lavorazioni artistiche del legno, del tessuto e del cuoio e dei materiali assimilati | 4.168 | 66,2% |
| Operai dei rivestimenti metallici, della galvanoplastica e per la fabbricazione di prodotti fotografici | 3.847 | 63,8% |
| Conduttori di forni ed altri impianti per la lavorazione del vetro, della ceramica e di materiali assimilati | 2.554 | 59,1% |
| Conduttori di impianti per la trasformazione del legno e la fabbricazione della carta | 1.802 | 62,5% |
| Vasai, soffiatori e formatori di vetrerie e professioni assimilate | 1.643 | 57,1% |
| Operai addetti a macchinari in impianti per la produzione in serie di articoli in legno | 1.290 | 59,5% |

#### G23: Esercenti ed addetti nelle attività di ristorazione

Il gruppo unisce la ristorazione e le attività ricettive. Comprende 2
professioni, con 991.803 transizioni in uscita e 915.816 in entrata; la
quota delle uscite dovuta alla professione principale è 99,95%. La quota
interna è 66,6%; tra i cambi di professione in uscita, la quota che
resta nel gruppo è 0,1%. Tra le professioni del gruppo le transizioni
sono in media 1,74 volte quelle attese. Le unità più vicine sono G16:
Artigiani ed operai specializzati del… (rapporto 1,08) e G21: Personale
non qualificato nei servizi… (rapporto 0,85).

| Professione | Transizioni in uscita | Verso il gruppo |
|:---|---:|---:|
| Esercenti ed addetti nelle attività di ristorazione | 991.355 | 64,1% |
| Esercenti nelle attività ricettive | 448 | 53,8% |

#### G21: Personale non qualificato nei servizi di pulizia di uffici, alberghi, navi, ristoranti, aree pubbliche e veicoli

Il gruppo riunisce le professioni della pulizia e i servizi domestici.
Comprende 3 professioni, con 610.229 transizioni in uscita e 575.163 in
entrata; la quota delle uscite dovuta alla professione principale è
56,91%. La quota interna è 51,5%; tra i cambi di professione in uscita,
la quota che resta nel gruppo è 19,1%. Tra le professioni del gruppo le
transizioni sono in media 2,58 volte quelle attese. Le unità più vicine
sono G15: Professioni qualificate nei servizi p… (rapporto 1,30) e G23:
Esercenti ed addetti nelle attività d… (rapporto 0,85).

| Professione | Transizioni in uscita | Verso il gruppo |
|:---|---:|---:|
| Personale non qualificato nei servizi di pulizia di uffici, alberghi, navi, ristoranti, aree pubbliche e veicoli | 347.301 | 50,1% |
| Artigiani ed operai specializzati addetti alla pulizia ed all’igiene degli edifici | 133.507 | 49,9% |
| Personale non qualificato addetto ai servizi domestici | 129.421 | 49,9% |

#### G22: Addetti alle vendite

Il gruppo unisce gli addetti alle vendite e i venditori ambulanti.
Comprende 2 professioni, con 579.200 transizioni in uscita e 535.133 in
entrata; la quota delle uscite dovuta alla professione principale è
99,46%. La quota interna è 51,6%; tra i cambi di professione in uscita,
la quota che resta nel gruppo è 0,3%. Tra le professioni del gruppo le
transizioni sono in media 2,17 volte quelle attese. Le unità più vicine
sono G16: Artigiani ed operai specializzati del… (rapporto 1,43) e G7:
Addetti all’accoglienza e all’informa… (rapporto 1,14).

| Professione          | Transizioni in uscita | Verso il gruppo |
|:---------------------|----------------------:|----------------:|
| Addetti alle vendite |               576.084 |           49,7% |
| Venditori ambulanti  |                 3.116 |           40,4% |

#### G7: Addetti all’accoglienza e all’informazione della clientela

Il gruppo riunisce professioni d’ufficio, commerciali, finanziarie e
informatiche, dagli addetti agli specialisti, e gli specialisti in
scienze sociali e giuridiche. Comprende 15 professioni, con 507.826
transizioni in uscita e 536.692 in entrata; la quota delle uscite dovuta
alla professione principale è 25,35%. La quota interna è 48,9%; tra i
cambi di professione in uscita, la quota che resta nel gruppo è 26,9%.
Tra le professioni del gruppo le transizioni sono in media 4,40 volte
quelle attese. Le unità più vicine sono G11: Addetti alla segreteria e
agli affari… (rapporto 2,38) e G1: Ingegneri e professioni assimilate
(rapporto 2,14).

| Professione | Transizioni in uscita | Verso il gruppo |
|:---|---:|---:|
| Addetti all’accoglienza e all’informazione della clientela | 128.749 | 48,0% |
| Tecnici dei rapporti con i mercati | 72.196 | 51,2% |
| Altre professioni qualificate nelle attività commerciali | 63.284 | 49,7% |
| Specialisti delle scienze gestionali, commerciali e bancarie | 63.185 | 56,6% |
| Tecnici informatici, telematici e delle telecomunicazioni | 29.835 | 56,4% |
| Addetti all’archiviazione e conservazione della documentazione | 29.259 | 31,2% |
| Addetti al controllo di documenti e allo smistamento e recapito della posta | 25.402 | 36,9% |
| Analisiti e specialisti nella progettazione di applicazioni | 24.792 | 67,8% |
| Addetti alle macchine d’ufficio | 17.410 | 50,1% |
| Tecnici della distribuzione commerciale e professioni assimilate | 16.395 | 41,0% |
| Tecnici delle attività finanziarie ed assicurative | 13.356 | 59,9% |
| Addetti agli sportelli e ai movimenti di denaro | 13.314 | 52,9% |
| Specialisti in scienze sociali | 4.674 | 60,6% |
| Specialisti di reti e di database | 4.592 | 64,9% |
| Specialisti in scienze giuridiche | 1.383 | 59,1% |

#### G18: Docenti di scuola primaria, pre-primaria e professioni assimilate

Il gruppo riunisce le professioni dell’insegnamento e della formazione e
gli specialisti in discipline religiose e teologiche. Comprende 4
professioni, con 478.433 transizioni in uscita e 505.556 in entrata; la
quota delle uscite dovuta alla professione principale è 42,34%. La quota
interna è 86,3%; tra i cambi di professione in uscita, la quota che
resta nel gruppo è 59,3%. Tra le professioni del gruppo le transizioni
sono in media 3,61 volte quelle attese. Le unità più vicine sono G15:
Professioni qualificate nei servizi p… (rapporto 0,67) e G17:
Professioni qualificate nei servizi r… (rapporto 0,67).

| Professione | Transizioni in uscita | Verso il gruppo |
|:---|---:|---:|
| Docenti di scuola primaria, pre-primaria e professioni assimilate | 202.590 | 89,3% |
| Docenti di scuola secondaria, post-secondaria e professioni assimilate | 157.780 | 91,7% |
| Altri specialisti dell’educazione e della formazione | 117.217 | 83,9% |
| Specialisti in discipline religiose e teologiche | 846 | 92,8% |

#### G20: Specialisti in discipline artistico-espressive

Il gruppo riunisce le professioni dello spettacolo, della cultura e dei
servizi ricreativi. Comprende 6 professioni, con 492.207 transizioni in
uscita e 485.687 in entrata; la quota delle uscite dovuta alla
professione principale è 63,02%. La quota interna è 85,1%; tra i cambi
di professione in uscita, la quota che resta nel gruppo è 27,7%. Tra le
professioni del gruppo le transizioni sono in media 2,33 volte quelle
attese. Le unità più vicine sono G17: Professioni qualificate nei
servizi r… (rapporto 0,47) e G7: Addetti all’accoglienza e all’informa…
(rapporto 0,42).

| Professione | Transizioni in uscita | Verso il gruppo |
|:---|---:|---:|
| Specialisti in discipline artistico-espressive | 310.194 | 87,4% |
| Tecnici di apparecchiature ottiche e audio-video | 82.849 | 84,2% |
| Tecnici dei servizi ricreativi | 45.672 | 80,5% |
| Tecnici dei servizi culturali | 21.743 | 75,4% |
| Personale non qualificato nei servizi ricreativi e culturali | 16.538 | 54,2% |
| Artigiani ed operai specializzati dell’industria dello spettacolo | 15.211 | 86,9% |

#### G15: Professioni qualificate nei servizi personali ed assimilati

Il gruppo riunisce professioni dei servizi alla persona, della sanità e
dei servizi sociali. Comprende 4 professioni, con 407.181 transizioni in
uscita e 429.449 in entrata; la quota delle uscite dovuta alla
professione principale è 67,76%. La quota interna è 70,0%; tra i cambi
di professione in uscita, la quota che resta nel gruppo è 24,8%. Tra le
professioni del gruppo le transizioni sono in media 4,34 volte quelle
attese. Le unità più vicine sono G21: Personale non qualificato nei
servizi… (rapporto 1,30) e Personale non qualificato nei servizi…
(rapporto 0,75).

| Professione | Transizioni in uscita | Verso il gruppo |
|:---|---:|---:|
| Professioni qualificate nei servizi personali ed assimilati | 275.921 | 74,0% |
| Tecnici della salute | 68.657 | 68,1% |
| Professioni qualificate nei servizi sanitari e sociali | 33.112 | 78,8% |
| Tecnici dei servizi sociali | 29.491 | 53,0% |

## 7. Note e limiti

- **Parità con
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).**
  Con le impostazioni predefinite (`has_margins = TRUE`,
  `reduce_density = FALSE`, `symmetric_method = "sum"`)
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  restituisce gli stessi `segment.list` e `mat.list` di
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  con gli stessi `segment.levels`, `cut.off` e `small.cell.reduction`,
  qualunque sia `use_maximal_cliques`.
- **Soglia e celle piccole.** Alzare `cut.off` toglie dalla rete le
  coppie più deboli: i gruppi diventano più piccoli e più numerosi.
  `small.cell.reduction` azzera, prima del calcolo dei pesi, le celle
  con meno transizioni del valore indicato, così le coppie con flussi
  molto piccoli non creano collegamenti.
- **Riduzione della densità.**
  [`reduce_density()`](https://gmontaletti.github.io/MONECA/reference/reduce_density.md)
  semplifica la tabella prima della formazione dei gruppi; è descritta
  nella vignetta
  [`vignette("reduce_density_guida_it", package = "moneca")`](https://gmontaletti.github.io/MONECA/articles/reduce_density_guida_it.md).
  Con `moneca_fast2(mx, reduce_density = "auto")` su questa tabella i
  gruppi cambiano: `segment.list` ha 127, 31, 18, 13 elementi per
  livello, contro 127, 23, 7, 3 con le impostazioni predefinite. Il
  risultato coincide con quello di
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  con le impostazioni predefinite, che applica la riduzione con la
  stessa regola (verificato durante la compilazione della vignetta).
  Differisce invece dal risultato di
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
  perché la riduzione cambia la rete su cui si cercano i gruppi.
- **Opzioni non disponibili.**
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  non supporta `max.clique.size`, `use.sparse`, `min.density`,
  `isolates` e `progress` di
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md);
  in questi casi si usa
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md),
  che però elenca le cliques ed è praticabile solo su tabelle piccole
  (sezione 4.0). Le matrici sparse del pacchetto Matrix sono accettate
  dalla versione 1.9.0; con esse non sono disponibili `cut.off < 0`,
  `auto_tune` e `reduce_density`.
- **Unità di analisi.** I conteggi sono transizioni, non persone: chi
  cambia lavoro più spesso pesa di più. I gruppi descrivono quindi i
  percorsi più frequenti tra professioni, non la composizione della
  popolazione dei lavoratori.
