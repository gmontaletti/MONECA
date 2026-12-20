# moneca_fast2(): documentazione tecnica dell'implementazione

``` r

library(moneca)

# Formattazione dei numeri all'italiana
fmt_d <- function(x, d = 1) {
  formatC(x, format = "f", digits = d, big.mark = ".", decimal.mark = ",")
}
# Matrice di numeri come testo, con le celle mancanti vuote
fmt_mat <- function(m, d = 2) {
  out <- ifelse(is.na(m), "", fmt_d(m, d))
  matrix(out, nrow(m), dimnames = dimnames(m))
}
# Codice di una funzione del pacchetto, interna o esportata
mostra <- function(nome) {
  cat(deparse(get(nome, envir = asNamespace("moneca")), width.cutoff = 70L),
      sep = "\n")
}
# Messaggio di errore di un'espressione, senza interrompere la compilazione
errore <- function(expr) {
  tryCatch({
    expr
    "nessun errore"
  }, error = conditionMessage)
}
# moneca() e find.segments() stampano una barra di avanzamento
silenzioso <- function(expr) {
  invisible(utils::capture.output(res <- expr))
  res
}
```

## 1. Scopo e ambito

Questo documento segue una chiamata a
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
funzione per funzione, nell’ordine in cui il codice di
`R/moneca_fast2.R` la esegue. Per ogni passo riporta il codice della
funzione interna, la esegue su un esempio e commenta lo stato
intermedio. Le funzioni interne non sono esportate e si chiamano con
`moneca:::`.

Il documento presuppone la conoscenza del metodo MONECA. La vignetta
“moneca_fast2(): funzionamento e applicazione alla mobilità tra
professioni in Lombardia”
([`vignette("moneca_fast2_guida_it", package = "moneca")`](https://gmontaletti.github.io/MONECA/articles/moneca_fast2_guida_it.md))
descrive il metodo su un esempio di sei categorie e lo applica ai dati
lombardi; qui non si ripetono né quell’esempio né l’applicazione.

La firma della funzione è la seguente:

``` r

args(moneca_fast2)
#> function (mx, segment.levels = 3, cut.off = 1, mode = "symmetric", 
#>     delete.upper.tri = TRUE, small.cell.reduction = 0, auto_tune = FALSE, 
#>     tune_method = "stability", tune_verbose = FALSE, use_maximal_cliques = FALSE, 
#>     has_margins = TRUE, reduce_density = FALSE, density_params = list(), 
#>     symmetric_method = "sum") 
#> NULL
```

Gli argomenti `mode`, `delete.upper.tri` e `use_maximal_cliques` sono
accettati per compatibilità con
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) e
non hanno effetto (paragrafo 5).

Ogni affermazione di equivalenza con
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) è
accompagnata da un controllo
[`stopifnot()`](https://rdrr.io/r/base/stopifnot.html): se il codice
cambia e l’affermazione non vale più, la compilazione della vignetta si
interrompe.

## 2. Mappa del codice

Il file `R/moneca_fast2.R` è diviso in sei sezioni. La tabella elenca le
funzioni, il loro ruolo e la parte di
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
(o di
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md))
a cui corrispondono. Le funzioni `make.segments()`, `segment.matrix()`,
`level.down()` e `create.segments()` sono definite all’interno del corpo
di
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
(`R/moneca_original.R`) e non sono accessibili dall’esterno;
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md)
e
[`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md)
sono in `R/analytical_functions.R`.

| Sez. | Funzione | Ruolo | Corrispettivo |
|:---|:---|:---|:---|
| 1 | `weight_matrix_nogc()` | rischi relativi osservati/attesi, senza [`gc()`](https://rdrr.io/r/base/gc.html) | [`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md) |
| 1 | `.mf2_level_weights()` | matrice dei pesi di un livello, simmetrizzazione `"sum"` o `"min"` | prima parte di `make.segments()`; `make.segments.fast()` di [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md) per `"min"` |
| 2 | `.mf2_adjacency()` | matrice logica di adiacenza della rete | `NA` → 0 e [`moneca_graph_from_adjacency()`](https://gmontaletti.github.io/MONECA/reference/moneca_graph_from_adjacency.md) in `make.segments()` |
| 2 | `.mf2_sorted_edges()` | archi da esaminare, in ordine decrescente di peso | prime righe di [`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md) |
| 2 | `.mf2_merge()` | ciclo di fusione con il controllo delle coppie incrociate | ciclo di [`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md) con `clique.test()` e l’elenco delle cliques |
| 2 | `.mf2_finalize()` | nodi liberi come singoletti, rinumerazione dei gruppi | ultime righe di [`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md) |
| 2 | `.mf2_find_segments()` | segmenti di un livello (unisce le tre funzioni precedenti) | `make.segments()` + [`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md) |
| 3 | `.mf2_segment_matrix()` | aggregazione della tabella per segmenti | `segment.matrix()` |
| 3 | `.mf2_level_down()` | riproiezione dei segmenti sul livello inferiore | `level.down()` |
| 3 | `.mf2_create_segments()` | costruzione di `segment.list` | `create.segments()` |
| 4 | `.mf2_detect_margins()` | riconoscimento della riga e colonna dei totali | `detect_has_margins()` di [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md) |
| 4 | `.mf2_add_margins()` | aggiunta della riga e colonna dei totali | aggiunta dei margini in [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md) |
| 5 | `.mf2_check_number()`, `.mf2_check_flag()` | validazione degli argomenti | nessuno |
| 6 | [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md) | funzione esportata: validazione, margini, riduzione, livelli, output | [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) |

## 3. Percorso di una chiamata, passo per passo

### 3.0 L’esempio di lavoro

L’esempio è una tabella di sette categorie, da A a G, con flussi
simmetrici. I conteggi sono scelti in modo che il ciclo di fusione
presenti tutti i casi che il codice distingue: la nascita di un gruppo
da due nodi liberi, l’aggiunta di un nodo libero a un gruppo, la fusione
di due gruppi in cui il gruppo più grande ha l’identificativo più alto,
un test di fusione rifiutato e gli archi interni a un gruppo già
formato.

``` r

nomi <- LETTERS[1:7]
core <- matrix(4, 7, 7, dimnames = list(nomi, nomi))
diag(core) <- 150
coppia <- function(m, a, b, v) {
  m[a, b] <- v
  m[b, a] <- v
  m
}
core <- coppia(core, "F", "G", 60)
core <- coppia(core, "C", "D", 52)
core <- coppia(core, "C", "E", 46)
core <- coppia(core, "E", "G", 40)
core <- coppia(core, "A", "B", 36)
core <- coppia(core, "B", "C", 30)
for (p in list(c("D", "E"), c("D", "F"), c("E", "F"), c("D", "G"))) {
  core <- coppia(core, p[1], p[2], 30)
}
for (p in list(c("C", "F"), c("C", "G"))) {
  core <- coppia(core, p[1], p[2], 34)
}
knitr::kable(core, caption = "Conteggi dell'esempio (senza totali)")
```

|     |   A |   B |   C |   D |   E |   F |   G |
|:----|----:|----:|----:|----:|----:|----:|----:|
| A   | 150 |  36 |   4 |   4 |   4 |   4 |   4 |
| B   |  36 | 150 |  30 |   4 |   4 |   4 |   4 |
| C   |   4 |  30 | 150 |  52 |  46 |  34 |  34 |
| D   |   4 |   4 |  52 | 150 |  30 |  30 |  30 |
| E   |   4 |   4 |  46 |  30 | 150 |  30 |  40 |
| F   |   4 |   4 |  34 |  30 |  30 | 150 |  60 |
| G   |   4 |   4 |  34 |  30 |  40 |  60 | 150 |

Conteggi dell’esempio (senza totali) {.table}

### 3.1 Validazione

La sezione 6.1 di
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
controlla l’input prima di qualsiasi calcolo. `mx` deve essere una
matrice numerica quadrata; un `data.frame` è convertito con
[`as.matrix()`](https://rdrr.io/r/base/matrix.html), una matrice sparsa
del pacchetto Matrix (dalla versione 1.9.0) seleziona il percorso
sparso, che non è descritto in questo documento. Gli argomenti numerici
scalari passano per `.mf2_check_number()`, quelli che ammettono `TRUE`,
`FALSE` o `"auto"` per `.mf2_check_flag()`:

``` r

mostra(".mf2_check_number")
function (x, name) 
{
    if (!is.numeric(x) || length(x) != 1L || is.na(x)) {
        stop(name, " must be a single non-missing number", call. = FALSE)
    }
    invisible(TRUE)
}
mostra(".mf2_check_flag")
function (x, name, allowed_string) 
{
    ok <- identical(x, TRUE) || identical(x, FALSE) || identical(x, allowed_string)
    if (!ok) {
        stop(name, " must be TRUE, FALSE or \"", allowed_string, "\"", 
            call. = FALSE)
    }
    invisible(TRUE)
}
```

`.mf2_check_flag()` usa
[`identical()`](https://rdrr.io/r/base/identical.html): un vettore come
`c(TRUE, TRUE)` o una stringa diversa da `"auto"` sono rifiutati. Alcuni
esempi:

``` r

errore(moneca_fast2(core[1:3, ]))
#> [1] "mx must be square, got 3 rows and 7 columns"
errore(moneca_fast2(core, cut.off = NA))
#> [1] "cut.off must be a single non-missing number"
errore(moneca_fast2(core, segment.levels = 0))
#> [1] "segment.levels must be at least 1"
errore(moneca_fast2(core, has_margins = "si"))
#> [1] "has_margins must be TRUE, FALSE or \"auto\""
errore(moneca_fast2(core, symmetric_method = "max"))
#> [1] "symmetric_method must be 'sum' or 'min', got: 'max'"
```

Dopo l’eventuale aggiunta dei margini (paragrafo 3.2) la funzione
verifica che restino almeno due categorie oltre alla riga dei totali.

### 3.2 Margini

[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
assume che l’ultima riga e l’ultima colonna di `mx` contengano i totali.
In
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
l’argomento `has_margins` ha tre valori:

- `TRUE` (predefinito, come
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)):
  l’ultima riga e colonna sono i totali, senza alcun controllo;
- `FALSE`: `mx` è la sola matrice dei conteggi e i totali vengono
  aggiunti da `.mf2_add_margins()`;
- `"auto"`: i totali vengono aggiunti solo se `.mf2_detect_margins()`
  non li riconosce.

``` r

mostra(".mf2_detect_margins")
function (mx) 
{
    if (inherits(mx, "sparseMatrix")) {
        return(.mf2_detect_margins_sparse(mx))
    }
    n <- nrow(mx)
    if (n < 3 || nrow(mx) != ncol(mx)) {
        return(FALSE)
    }
    core <- mx[1:(n - 1), 1:(n - 1)]
    tol <- max(sum(core) * 1e-06, 1)
    last_row_matches <- all(abs(as.numeric(mx[n, 1:(n - 1)]) - colSums(core)) < 
        tol)
    last_col_matches <- all(abs(as.numeric(mx[1:(n - 1), n]) - rowSums(core)) < 
        tol)
    corner_matches <- abs(as.numeric(mx[n, n]) - sum(core)) < tol
    last_row_matches && last_col_matches && corner_matches
}
```

La regola confronta l’ultima riga con le somme per colonna della matrice
interna, l’ultima colonna con le somme per riga e l’angolo con il totale
generale. La tolleranza è `max(sum(core) * 1e-6, 1)`: almeno un’unità, e
una parte per milione del totale per le tabelle grandi. Con meno di tre
righe la funzione restituisce `FALSE`.

``` r

mx <- moneca:::.mf2_add_margins(core)
mx["Total", ]
#>     A     B     C     D     E     F     G Total 
#>   206   232   350   300   304   312   322  2026

moneca:::.mf2_detect_margins(mx)
#> [1] TRUE
moneca:::.mf2_detect_margins(core)
#> [1] FALSE

# Uno scarto inferiore alla tolleranza (qui 1) è accettato, uno superiore no
mx_quasi <- mx
mx_quasi["Total", "A"] <- mx_quasi["Total", "A"] + 0.5
moneca:::.mf2_detect_margins(mx_quasi)
#> [1] TRUE
mx_quasi["Total", "A"] <- mx_quasi["Total", "A"] + 2
moneca:::.mf2_detect_margins(mx_quasi)
#> [1] FALSE
```

I tre valori di `has_margins` portano allo stesso risultato quando sono
usati in modo coerente con l’input; cambia solo l’indicatore
`margins_added`:

``` r

r_true <- moneca_fast2(mx)
r_false <- moneca_fast2(core, has_margins = FALSE)
r_auto_mx <- moneca_fast2(mx, has_margins = "auto")
r_auto_core <- moneca_fast2(core, has_margins = "auto")
c(r_true$margins_added, r_false$margins_added,
  r_auto_mx$margins_added, r_auto_core$margins_added)
#> [1] FALSE  TRUE FALSE  TRUE
stopifnot(
  identical(r_true$segment.list, r_false$segment.list),
  identical(r_true$mat.list, r_false$mat.list),
  identical(r_true$segment.list, r_auto_mx$segment.list),
  identical(r_true$segment.list, r_auto_core$segment.list)
)
```

Con `has_margins = TRUE` applicato a una matrice senza totali non si ha
un errore: l’ultima categoria (qui G) viene letta come riga dei totali e
l’analisi riguarda sei categorie invece di sette.

``` r

length(moneca_fast2(core)$segment.list[[1]])
#> [1] 6
length(r_true$segment.list[[1]])
#> [1] 7
```

### 3.3 Riduzione della densità

La sezione 6.3 decide se applicare
[`reduce_density()`](https://gmontaletti.github.io/MONECA/reference/reduce_density.md).
Con `TRUE` la riduzione è sempre applicata; con `"auto"` lo è quando la
tabella ha almeno 30 categorie e la quota di celle positive della
matrice interna supera 0,7 (la stessa regola di
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)).
Il valore predefinito è `FALSE`, come in
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).

``` r

n_cat <- nrow(mx) - 1
densita <- sum(mx[1:n_cat, 1:n_cat] > 0) / n_cat^2
c(categorie = n_cat, densita = densita)
#> categorie   densita 
#>         7         1
# Sull'esempio "auto" non applica la riduzione: meno di 30 categorie
is.null(moneca_fast2(mx, reduce_density = "auto")$density_reduction)
#> [1] TRUE
```

Due dettagli del codice:

- l’argomento `reduce_density` ha lo stesso nome della funzione
  esportata
  [`reduce_density()`](https://gmontaletti.github.io/MONECA/reference/reduce_density.md).
  Dentro
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  il nome indica l’argomento; la funzione si recupera con
  `get("reduce_density", envir = parent.env(environment()), mode = "function")`,
  cioè cercandola nell’ambiente che racchiude quello della chiamata, lo
  spazio dei nomi del pacchetto;
- quando la riduzione è attiva, la matrice ridotta, privata della classe
  e degli attributi, diventa `mx_topo`: determina la topologia (pesi,
  rete, gruppi), mentre `mat.list` aggrega sempre i conteggi originali.
  Ai livelli successivi le due matrici sono aggregate in parallelo con
  gli stessi segmenti.

L’esempio seguente usa una tabella sintetica di 40 categorie:

``` r

mx40 <- generate_mobility_data(n_classes = 40, seed = 3)
r40 <- moneca_fast2(mx40, reduce_density = TRUE)
str(r40$density_reduction)
#> List of 7
#>  $ method            : chr "svd"
#>  $ normalization     : chr "none"
#>  $ k                 : num 14
#>  $ variance_explained: num 0.839
#>  $ filter_quantile   : num 0.25
#>  $ original_total    : num 10000
#>  $ reduced_total     : num 9166
# mat.list[[1]] contiene i conteggi originali, non quelli ridotti
stopifnot(identical(r40$mat.list[[1]], mx40))
```

### 3.4 Pesi

Ogni livello calcola la matrice dei pesi con `.mf2_level_weights()`, che
per `symmetric_method = "sum"` e `auto_tune = FALSE` chiama
`weight_matrix_nogc()`:

``` r

mostra("weight_matrix_nogc")
function (mx, cut.off = 1, symmetric = TRUE, diagonal = NULL, small.cell.reduction = 0) 
{
    if (is.null(mx)) {
        stop("Input cannot be NULL")
    }
    if (!is.matrix(mx)) {
        mx <- tryCatch(as.matrix(mx), error = function(e) {
            stop("Input must be convertible to a matrix: ", e$message)
        })
    }
    l <- nrow(mx)
    if (l < 2) {
        stop("Matrix must have at least 2 rows and columns")
    }
    if (nrow(mx) != ncol(mx)) {
        stop("Matrix must be square (same number of rows and columns)")
    }
    o.r.s <- mx[-l, l]
    o.c.s <- mx[l, -l]
    total.total <- mx[l, l]
    total.mobility <- sum(mx[-l, -l])
    mx.1_exp <- (o.r.s/total.total) %*% t(o.c.s/total.total) * total.mobility
    mx.1i <- mx[-l, -l]
    if (small.cell.reduction > 0) {
        mx.1i[mx.1i < small.cell.reduction] <- 0
    }
    mx.1i <- mx.1i/mx.1_exp
    if (identical(symmetric, TRUE)) {
        mx.1i <- mx.1i + t(mx.1i)
    }
    mx.1i[mx.1i < cut.off] <- NA
    if (is.null(diagonal)) {
        diag(mx.1i) <- NA
    }
    mx.1i
}
```

Indicando con *r*_(i) e *c*_(j) i totali di riga e di colonna (ultima
colonna e ultima riga di `mx`), con *N* l’angolo `mx[l, l]` e con *M* la
somma della matrice interna, le transizioni attese sono

*E*_(ij) = (*r*_(i) / *N*) · (*c*_(j) / *N*) · *M*,

che con totali coerenti (*N* = *M*) coincide con *r*_(i)*c*_(j) / *N*. I
passi successivi sono: azzeramento delle celle inferiori a
`small.cell.reduction` (se positivo), rapporto osservati/attesi,
simmetrizzazione `w + t(w)`, valori inferiori a `cut.off` posti a `NA`,
diagonale posta a `NA`.

Il calcolo esplicito sull’esempio:

``` r

l <- nrow(mx)
attesi <- (mx[-l, l] / mx[l, l]) %*% t(mx[l, -l] / mx[l, l]) * sum(mx[-l, -l])
rr <- mx[-l, -l] / attesi
w_manuale <- rr + t(rr)
w_manuale[w_manuale < 1] <- NA
diag(w_manuale) <- NA

w <- moneca:::weight_matrix_nogc(mx, cut.off = 1)
knitr::kable(fmt_mat(w), caption = "Matrice dei pesi del livello 1")
```

|     | A    | B    | C    | D    | E    | F    | G    |
|:----|:-----|:-----|:-----|:-----|:-----|:-----|:-----|
| A   |      | 3,05 |      |      |      |      |      |
| B   | 3,05 |      | 1,50 |      |      |      |      |
| C   |      | 1,50 |      | 2,01 | 1,75 | 1,26 | 1,22 |
| D   |      |      | 2,01 |      | 1,33 | 1,30 | 1,26 |
| E   |      |      | 1,75 | 1,33 |      | 1,28 | 1,66 |
| F   |      |      | 1,26 | 1,30 | 1,28 |      | 2,42 |
| G   |      |      | 1,22 | 1,26 | 1,66 | 2,42 |      |

Matrice dei pesi del livello 1 {.table}

``` r

stopifnot(isTRUE(all.equal(w, w_manuale)))
```

`weight_matrix_nogc()` esegue le stesse espressioni di
[`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md),
nello stesso ordine, senza la chiamata
[`gc()`](https://rdrr.io/r/base/gc.html) che in
[`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md)
segue il calcolo dei rapporti. Il risultato è identico bit per bit,
anche con `small.cell.reduction` e con altre soglie:

``` r

stopifnot(
  identical(moneca:::weight_matrix_nogc(mx), weight.matrix(mx)),
  identical(
    moneca:::weight_matrix_nogc(mx, cut.off = 1.5, small.cell.reduction = 25),
    weight.matrix(mx, cut.off = 1.5, small.cell.reduction = 25)
  ),
  identical(moneca:::weight_matrix_nogc(mx40), weight.matrix(mx40))
)
```

Con `symmetric_method = "min"` la funzione calcola i rapporti senza
soglia e senza simmetrizzazione, poi prende `2 * pmin(w, t(w))`: una
coppia resta collegata solo se il flusso è superiore all’atteso in
entrambe le direzioni. Nell’esempio i flussi sono simmetrici e le due
regole coincidono; rendendo asimmetrico il flusso tra B e C, la regola
`"min"` elimina l’arco:

``` r

pesi_livello <- function(m, metodo) {
  moneca:::.mf2_level_weights(m, cut.off = 1, small.cell.reduction = 0,
                              symmetric_method = metodo, auto_tune = FALSE,
                              tune_method = "stability", tune_verbose = FALSE)
}
stopifnot(identical(is.na(pesi_livello(mx, "sum")),
                    is.na(pesi_livello(mx, "min"))))

core_asim <- core
core_asim["B", "C"] <- 58
core_asim["C", "B"] <- 2
mx_asim <- moneca:::.mf2_add_margins(core_asim)
c(sum = pesi_livello(mx_asim, "sum")["C", "B"],
  min = pesi_livello(mx_asim, "min")["C", "B"])
#>      sum      min 
#> 1.257331       NA
```

Con `auto_tune = TRUE` il calcolo è delegato a
[`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md),
che sceglie `small.cell.reduction` con
[`auto_tune_small_cell_reduction()`](https://gmontaletti.github.io/MONECA/reference/auto_tune_small_cell_reduction.md)
a ogni livello. Questo ramo non è ottimizzato e usa numeri casuali: la
parità con `moneca(auto_tune = TRUE)` richiede lo stesso seme, e non
vale con `tune_method = "performance"`, che sceglie in base a tempi di
esecuzione misurati.

### 3.5 Adiacenza

[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
costruisce la rete dalla matrice dei pesi sostituendo `NA` (e quindi
anche `NaN`) con 0 e passando il risultato a
[`moneca_graph_from_adjacency()`](https://gmontaletti.github.io/MONECA/reference/moneca_graph_from_adjacency.md):
c’è un arco dove il peso è diverso da zero. `.mf2_adjacency()` produce
la stessa informazione come matrice logica:

``` r

mostra(".mf2_adjacency")
function (w) 
{
    adj <- !is.na(w) & w != 0
    diag(adj) <- FALSE
    adj
}
```

Ne seguono tre casi limite, verificati sulla piccola matrice seguente:

- `NaN` (0/0, quando una categoria ha totali nulli) non è un arco;
- `Inf` (conteggio positivo con attesi nulli, per totali incoerenti) è
  un arco;
- un peso esattamente uguale a `cut.off` è un arco della rete, perché la
  soglia pone a `NA` solo i valori *inferiori* a `cut.off`.

``` r

w_casi <- matrix(c(
  NA,  Inf, 1,  NaN,
  Inf, NA,  2,  NA,
  1,   2,   NA, 3,
  NaN, NA,  3,  NA
), 4, dimnames = list(letters[1:4], letters[1:4]))
adj_casi <- moneca:::.mf2_adjacency(w_casi)
adj_casi
#>       a     b     c     d
#> a FALSE  TRUE  TRUE FALSE
#> b  TRUE FALSE  TRUE FALSE
#> c  TRUE  TRUE FALSE  TRUE
#> d FALSE FALSE  TRUE FALSE

# Stessa rete che moneca() costruisce con igraph
w_grafo <- w_casi
w_grafo[is.na(w_grafo)] <- 0
g_casi <- moneca:::moneca_graph_from_adjacency(
  adjmatrix = w_grafo, mode = "undirected", weighted = TRUE, diag = FALSE
)
stopifnot(identical(
  unname(adj_casi),
  unname(as.matrix(igraph::as_adjacency_matrix(g_casi, sparse = FALSE)) > 0)
))
```

Sull’esempio:

``` r

adj <- moneca:::.mf2_adjacency(w)
adj * 1L
#>   A B C D E F G
#> A 0 1 0 0 0 0 0
#> B 1 0 1 0 0 0 0
#> C 0 1 0 1 1 1 1
#> D 0 0 1 0 1 1 1
#> E 0 0 1 1 0 1 1
#> F 0 0 1 1 1 0 1
#> G 0 0 1 1 1 1 0
```

### 3.6 Archi ordinati

Gli archi che il ciclo di fusione esamina sono quelli del triangolo
inferiore con peso *strettamente* superiore a `cut.off`, in ordine
decrescente di peso:

``` r

mostra(".mf2_sorted_edges")
function (w, cut.off) 
{
    w[upper.tri(w)] <- NA
    edge_idx <- which(!is.na(w) & w > cut.off, arr.ind = TRUE)
    if (nrow(edge_idx) == 0L) {
        return(NULL)
    }
    edge_order <- order(w[edge_idx], decreasing = TRUE)
    edge_idx[edge_order, , drop = FALSE]
}
```

Le espressioni sono quelle di
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md)
con `delete.upper.tri = TRUE` (il valore usato da
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md),
che non passa l’argomento): `which(arr.ind = TRUE)` elenca le celle per
colonna, e `order(..., decreasing = TRUE)` ordina i pesi mantenendo, a
parità di peso, l’ordine di partenza. Poiché le due funzioni applicano
le stesse chiamate alla stessa matrice, la sequenza degli archi,
compresi i pareggi, è la stessa. Ogni riga contiene l’indice di riga `a`
e di colonna `b`, con `a > b`.

``` r

archi <- moneca:::.mf2_sorted_edges(w, cut.off = 1)
knitr::kable(data.frame(
  Rango = seq_len(nrow(archi)),
  a = nomi[archi[, 1]],
  b = nomi[archi[, 2]],
  Peso = fmt_d(w[archi], 3)
), align = "rllr", caption = "Archi nell'ordine in cui sono esaminati")
```

| Rango | a   | b   |  Peso |
|------:|:----|:----|------:|
|     1 | B   | A   | 3,052 |
|     2 | G   | F   | 2,420 |
|     3 | D   | C   | 2,007 |
|     4 | E   | C   | 1,752 |
|     5 | G   | E   | 1,656 |
|     6 | C   | B   | 1,497 |
|     7 | E   | D   | 1,333 |
|     8 | F   | D   | 1,299 |
|     9 | F   | E   | 1,282 |
|    10 | F   | C   | 1,262 |
|    11 | G   | D   | 1,258 |
|    12 | G   | C   | 1,222 |

Archi nell’ordine in cui sono esaminati {.table}

``` r


# Le stesse righe che find.segments() calcola all'inizio
mat <- w
mat[upper.tri(mat)] <- NA
idx <- which(!is.na(mat) & mat > 1, arr.ind = TRUE)
stopifnot(identical(archi, idx[order(mat[idx], decreasing = TRUE), ,
                               drop = FALSE]))
```

Il rango dell’arco nella sequenza (1, 2, …) diventa l’identificativo del
gruppo che l’arco eventualmente crea.

### 3.7 Ciclo di fusione

``` r

mostra(".mf2_merge")
function (sorted_edges, adj, n) 
{
    n_edges <- nrow(sorted_edges)
    edge_row <- sorted_edges[, 1L]
    edge_col <- sorted_edges[, 2L]
    group <- numeric(n)
    members <- vector("list", n_edges)
    for (i in seq_len(n_edges)) {
        a <- edge_row[i]
        b <- edge_col[i]
        ga <- group[a]
        gb <- group[b]
        if (ga == 0 && gb == 0) {
            group[c(a, b)] <- i
            members[[i]] <- c(a, b)
            next
        }
        if (ga == gb) {
            next
        }
        nodes_a <- if (ga == 0) 
            a
        else members[[ga]]
        nodes_b <- if (gb == 0) 
            b
        else members[[gb]]
        if (!all(adj[nodes_a, nodes_b])) {
            next
        }
        size_a <- if (ga == 0) 
            0L
        else length(nodes_a)
        size_b <- if (gb == 0) 
            0L
        else length(nodes_b)
        if (size_a > size_b || (size_a == size_b && ga < gb)) {
            win <- ga
            lose <- gb
        }
        else {
            win <- gb
            lose <- ga
        }
        merged <- c(nodes_a, nodes_b)
        group[merged] <- win
        members[[win]] <- merged
        if (lose != 0) {
            members[lose] <- list(NULL)
        }
    }
    group
}
```

Le strutture di stato sono due:

- `group`, vettore lungo quanto il numero di categorie: `group[v]` è
  l’identificativo del gruppo del nodo `v`, oppure 0 se il nodo è
  libero;
- `members`, lista indicizzata per identificativo: `members[[g]]`
  contiene i nodi del gruppo `g`. Evita di ricalcolare
  `which(group == g)` a ogni arco.

Per ogni arco (`a`, `b`), con `ga = group[a]` e `gb = group[b]`, il
codice distingue quattro casi:

1.  **due nodi liberi** (`ga == 0 && gb == 0`): nasce il gruppo con
    identificativo uguale al rango dell’arco, senza alcun test; l’arco
    stesso garantisce che i due nodi siano collegati (paragrafo 3.8);
2.  **stesso gruppo** (`ga == gb`): nessun cambiamento;
3.  **test fallito**: si considerano i nodi del gruppo di `a` (o il solo
    `a` se libero) e quelli del gruppo di `b`; se una delle coppie
    incrociate non è collegata (`!all(adj[nodes_a, nodes_b])`) l’arco è
    scartato;
4.  **fusione**: tutti i nodi passano al gruppo vincitore. Vince il
    gruppo con più membri, contando come 0 la dimensione di un nodo
    libero; a parità di dimensione vince l’identificativo minore, cioè
    il gruppo nato prima. Il gruppo perdente viene svuotato in
    `members`.

#### Traccia sull’esempio

La traccia seguente si ottiene eseguendo `moneca:::.mf2_merge()` sui
prefissi `archi[1:k, ]` della sequenza, per *k* = 1, 2, …: lo stato dopo
*k* archi è l’output della funzione sui primi *k* archi. Il confronto
tra stati consecutivi classifica ogni passo, senza riprodurre la logica
del ciclo.

``` r

n <- nrow(w)
stati <- lapply(seq_len(nrow(archi)), function(k) {
  moneca:::.mf2_merge(archi[1:k, , drop = FALSE], adj, n)
})
scrivi_gruppi <- function(g) {
  ids <- sort(unique(g[g > 0]))
  paste0(ids, ":{", vapply(ids, function(i) {
    paste(nomi[g == i], collapse = ",")
  }, ""), "}", collapse = " ")
}
dimensione <- function(stato, id) if (id == 0) 0L else sum(stato == id)

traccia <- do.call(rbind, lapply(seq_along(stati), function(k) {
  prima <- if (k == 1) numeric(n) else stati[[k - 1]]
  dopo <- stati[[k]]
  a <- archi[k, 1]
  b <- archi[k, 2]
  ga <- prima[a]
  gb <- prima[b]
  esito <- if (ga == 0 && gb == 0) {
    "nuovo gruppo"
  } else if (ga == gb) {
    "stesso gruppo"
  } else if (identical(dopo, prima)) {
    "rifiutata"
  } else if (ga == 0 || gb == 0) {
    "aggiunta nodo libero"
  } else {
    "fusione di gruppi"
  }
  # Coppie incrociate non collegate, solo per i test rifiutati (diagnostica)
  nodi_a <- if (ga == 0) a else which(prima == ga)
  nodi_b <- if (gb == 0) b else which(prima == gb)
  manca <- if (esito == "rifiutata") {
    which(!adj[nodi_a, nodi_b, drop = FALSE], arr.ind = TRUE)
  } else {
    matrix(integer(0), 0, 2)
  }
  data.frame(
    k = k,
    Arco = paste0(nomi[a], "–", nomi[b]),
    Peso = fmt_d(w[a, b], 3),
    `ga, gb` = paste(ga, gb, sep = ", "),
    `Dim.` = paste(dimensione(prima, ga), dimensione(prima, gb), sep = ", "),
    Esito = esito,
    Vincitore = if (esito %in% c("nuovo gruppo", "aggiunta nodo libero",
                                 "fusione di gruppi")) dopo[a] else NA,
    `Coppie mancanti` = if (nrow(manca) == 0) "" else
      paste(nomi[nodi_a[manca[, 1]]], nomi[nodi_b[manca[, 2]]],
            sep = "–", collapse = ", "),
    Gruppi = scrivi_gruppi(dopo),
    check.names = FALSE
  )
}))
knitr::kable(traccia, align = "rlrcclrlll",
             caption = "Traccia del ciclo di fusione (identificativo:{membri})")
```

| k | Arco | Peso | ga, gb | Dim. | Esito | Vincitore | Coppie mancanti | Gruppi |
|---:|:---|---:|:--:|:--:|:---|---:|:---|:---|
| 1 | B–A | 3,052 | 0, 0 | 0, 0 | nuovo gruppo | 1 |  | 1:{A,B} |
| 2 | G–F | 2,420 | 0, 0 | 0, 0 | nuovo gruppo | 2 |  | 1:{A,B} 2:{F,G} |
| 3 | D–C | 2,007 | 0, 0 | 0, 0 | nuovo gruppo | 3 |  | 1:{A,B} 2:{F,G} 3:{C,D} |
| 4 | E–C | 1,752 | 0, 3 | 0, 2 | aggiunta nodo libero | 3 |  | 1:{A,B} 2:{F,G} 3:{C,D,E} |
| 5 | G–E | 1,656 | 2, 3 | 2, 3 | fusione di gruppi | 3 |  | 1:{A,B} 3:{C,D,E,F,G} |
| 6 | C–B | 1,497 | 3, 1 | 5, 2 | rifiutata |  | C–A, D–A, E–A, F–A, G–A, D–B, E–B, F–B, G–B | 1:{A,B} 3:{C,D,E,F,G} |
| 7 | E–D | 1,333 | 3, 3 | 5, 5 | stesso gruppo |  |  | 1:{A,B} 3:{C,D,E,F,G} |
| 8 | F–D | 1,299 | 3, 3 | 5, 5 | stesso gruppo |  |  | 1:{A,B} 3:{C,D,E,F,G} |
| 9 | F–E | 1,282 | 3, 3 | 5, 5 | stesso gruppo |  |  | 1:{A,B} 3:{C,D,E,F,G} |
| 10 | F–C | 1,262 | 3, 3 | 5, 5 | stesso gruppo |  |  | 1:{A,B} 3:{C,D,E,F,G} |
| 11 | G–D | 1,258 | 3, 3 | 5, 5 | stesso gruppo |  |  | 1:{A,B} 3:{C,D,E,F,G} |
| 12 | G–C | 1,222 | 3, 3 | 5, 5 | stesso gruppo |  |  | 1:{A,B} 3:{C,D,E,F,G} |

Traccia del ciclo di fusione (identificativo:{membri}) {.table}

La traccia mostra i casi del ciclo:

- ai passi 1, 2 e 3 nascono i gruppi {A, B}, {F, G} e {C, D}, con
  identificativi 1, 2 e 3 (il rango dell’arco);
- al passo 4 il nodo libero E entra nel gruppo 3: le coppie E–C ed E–D
  sono collegate. Il nodo libero ha dimensione 0 e vince il gruppo;
- al passo 5 l’arco G–E mette a confronto il gruppo 2 ({F, G}, due
  membri) e il gruppo 3 ({C, D, E}, tre membri). Le sei coppie
  incrociate sono collegate e i gruppi si uniscono. Vince il gruppo 3,
  il più grande, anche se il suo identificativo è maggiore:
  l’identificativo decide solo a parità di dimensione;
- al passo 6 l’arco C–B propone di unire {A, B} con il gruppo di cinque
  categorie. Mancano nove coppie incrociate, tra cui C–A: il test
  fallisce e i gruppi restano separati. L’arco C–B resta comunque un
  arco della rete;
- gli archi successivi collegano nodi dello stesso gruppo e non cambiano
  lo stato.

#### Regola del vincitore a parità di dimensione

L’esempio non contiene una fusione tra gruppi di uguale dimensione. La
matrice dei pesi seguente, costruita a mano, ne produce una (arco b–c
tra {a, b} e {c, d}) e contiene anche un test rifiutato per un nodo
libero (e è collegato solo ad a):

``` r

nomi_p <- letters[1:5]
w_p <- matrix(NA_real_, 5, 5, dimnames = list(nomi_p, nomi_p))
pesi_p <- rbind(c("a", "b", 5), c("c", "d", 4), c("b", "c", 3),
                c("a", "e", 2.5), c("a", "c", 1.5), c("a", "d", 1.5),
                c("b", "d", 1.5))
for (i in seq_len(nrow(pesi_p))) {
  w_p[pesi_p[i, 1], pesi_p[i, 2]] <- as.numeric(pesi_p[i, 3])
  w_p[pesi_p[i, 2], pesi_p[i, 1]] <- as.numeric(pesi_p[i, 3])
}
archi_p <- moneca:::.mf2_sorted_edges(w_p, 1)
adj_p <- moneca:::.mf2_adjacency(w_p)
stati_p <- lapply(1:4, function(k) {
  moneca:::.mf2_merge(archi_p[1:k, , drop = FALSE], adj_p, 5)
})
do.call(rbind, stati_p)
#>      [,1] [,2] [,3] [,4] [,5]
#> [1,]    1    1    0    0    0
#> [2,]    1    1    2    2    0
#> [3,]    1    1    1    1    0
#> [4,]    1    1    1    1    0
stopifnot(
  identical(stati_p[[3]], c(1, 1, 1, 1, 0)),  # vince il gruppo 1
  identical(stati_p[[4]], stati_p[[3]])       # e resta libero
)
```

Dopo il terzo arco i quattro nodi hanno identificativo 1: a parità di
dimensione (due e due) vince il gruppo nato per primo. Il quarto arco
(a–e) non cambia nulla, perché e non è collegato a b, c e d.

### 3.8 Equivalenza con il test delle cliques

#### Proposizione

In
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md)
una fusione è accettata quando l’insieme *U* = *A* ∪ *B* (i membri dei
due gruppi, o il nodo libero) è contenuto in almeno una delle cliques
della rete. In `.mf2_merge()` è accettata quando `all(adj[A, B])`. Le
due condizioni coincidono, sotto l’ipotesi `cut.off >= 0` discussa
nell’osservazione finale.

#### Dimostrazione

1.  *Un insieme di nodi è contenuto in una clique se e solo se è
    completo* (tutte le coppie collegate). Se *U* ⊆ *K* con *K* clique,
    ogni coppia di *U* è una coppia di *K* ed è collegata. Viceversa, se
    *U* è completo, *U* stesso è una clique, e quindi è contenuto in una
    clique massimale. L’equivalenza vale sia per l’elenco di tutte le
    cliques (`use_maximal_cliques = FALSE`) sia per quello delle sole
    massimali (`TRUE`): per questo l’argomento non ha effetto sul
    risultato.
2.  *Invariante: ogni gruppo è completo.* Un gruppo nasce da un arco con
    peso superiore a `cut.off`; con `cut.off >= 0` il peso è positivo e
    non mancante, quindi la coppia è collegata nella rete. Un gruppo
    cresce solo per fusione di due insiemi *A* e *B* che soddisfano il
    test; se *A* e *B* sono completi e tutte le coppie incrociate sono
    collegate, *A* ∪ *B* è completo.
3.  *Riduzione del test.* Per l’invariante le coppie interne ad *A* e a
    *B* sono già collegate. *A* ∪ *B* è completo se e solo se lo sono le
    coppie incrociate, cioè se `all(adj[A, B])`. Per il punto 1 questo
    equivale al test di
    [`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md).

Gli altri elementi del ciclo coincidono per costruzione: la sequenza
degli archi (paragrafo 3.6), la creazione di un gruppo da due nodi
liberi senza test, con identificativo pari al rango dell’arco
(`group[max.ind] <- i` in
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md)),
e il caso di due nodi già nello stesso gruppo. In
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md)
questo caso non è saltato in modo esplicito: l’insieme candidato
coincide con il gruppo, che è completo, il test riesce e il gruppo viene
riassegnato a sé stesso, senza effetti.

#### Regola del vincitore

In
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md)
il vincitore è calcolato così:

``` r

group.candidates <- group.candidates[group.candidates != 0]
group.members    <- which(group %in% group.candidates)
group.size       <- table(group[group.members])
group.assigned   <- as.numeric(names(group.size))[which.max(group.size)[1]]
```

- un nodo libero ha identificativo 0 ed è escluso da `group.candidates`:
  non compare nella tabella, e vince l’unico gruppo presente. Equivale a
  dare al nodo libero dimensione 0, come in `.mf2_merge()`;
- con due gruppi, [`table()`](https://rdrr.io/r/base/table.html) conta i
  membri di ciascuno. [`table()`](https://rdrr.io/r/base/table.html)
  converte il vettore numerico in fattore con livelli `sort(unique(x))`,
  quindi in ordine numerico crescente degli identificativi;
- [`which.max()`](https://rdrr.io/r/base/which.min.html) restituisce la
  posizione del *primo* massimo: vince il gruppo più grande e, a parità,
  quello con identificativo minore. È la condizione
  `size_a > size_b || (size_a == size_b && ga < gb)` di `.mf2_merge()`.

#### Osservazione: soglie negative

Con `cut.off < 0` può essere esaminato un arco di peso esattamente 0,
che non è un arco della rete; due nodi liberi formano allora un gruppo
non completo e l’invariante del punto 2 non vale. I risultati coincidono
comunque: gli archi sono esaminati in ordine decrescente e i pesi non
sono negativi per tabelle con conteggi non negativi, quindi dopo il
primo arco di peso 0 tutti gli archi hanno peso 0. Ogni test successivo
include la coppia dell’arco stesso, che non è collegata, e fallisce in
entrambe le implementazioni; la creazione di gruppi da due nodi liberi è
identica.

#### Controllo empirico

La funzione di riferimento si alimenta con le cliques della rete che
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
costruisce, sia tutte sia le sole massimali.
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md)
stampa una barra di avanzamento, che si sopprime:

``` r

segmenti_riferimento <- function(w, massimali) {
  wg <- w
  wg[is.na(wg)] <- 0
  g <- moneca:::moneca_graph_from_adjacency(
    adjmatrix = wg, mode = "undirected", weighted = TRUE, diag = FALSE
  )
  cl <- if (massimali) moneca:::moneca_max_cliques(g) else
    moneca:::moneca_cliques(g)
  silenzioso(moneca:::find.segments(w, cl, cut.off = 1))
}

seg1 <- moneca:::.mf2_find_segments(w, cut.off = 1)
stopifnot(
  identical(seg1, segmenti_riferimento(w, massimali = FALSE)),
  identical(seg1, segmenti_riferimento(w, massimali = TRUE)),
  identical(moneca:::.mf2_find_segments(w_p, 1),
            segmenti_riferimento(w_p, massimali = FALSE))
)

# Alcune tabelle sintetiche
for (s in 1:5) {
  ws <- weight.matrix(generate_mobility_data(n_classes = 12, seed = s))
  stopifnot(identical(moneca:::.mf2_find_segments(ws, 1),
                      segmenti_riferimento(ws, massimali = FALSE)))
}
```

### 3.9 Chiusura del livello

`.mf2_finalize()` replica le ultime righe di
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md):

``` r

mostra(".mf2_finalize")
function (group, w) 
{
    names(group) <- rownames(w)
    is_free <- group == 0
    n_free <- sum(is_free)
    if (n_free > 0L) {
        group[is_free] <- seq_len(n_free) + max(group)
    }
    membership <- as.factor(group)
    levels(membership) <- seq_len(nlevels(membership))
    cliques <- unname(split(seq_along(membership), membership))
    list(membership = membership, cliques = cliques)
}
mostra(".mf2_find_segments")
function (w, cut.off) 
{
    n <- nrow(w)
    is_sparse <- inherits(w, "sparseMatrix")
    sorted_edges <- if (is_sparse) {
        .mf2_sorted_edges_sparse(w, cut.off)
    }
    else {
        .mf2_sorted_edges(w, cut.off)
    }
    if (is.null(sorted_edges)) {
        return(list(membership = as.factor(rep(1, n)), cliques = list(1:n)))
    }
    group <- if (is_sparse) {
        .mf2_merge_sparse_cpp(sorted_edges[, 1L], sorted_edges[, 2L], n, 
            w@p, w@i)
    }
    else {
        .mf2_merge(sorted_edges, .mf2_adjacency(w), n)
    }
    .mf2_finalize(group, w)
}
```

I nodi rimasti liberi ricevono identificativi successivi al massimo
(`max(group) + 1, ...`), nell’ordine degli indici;
[`as.factor()`](https://rdrr.io/r/base/factor.html) ordina i livelli per
identificativo crescente e la rinumerazione li porta a 1, 2, … I
segmenti risultano quindi ordinati per identificativo del gruppo (il
rango dell’arco che ha creato il gruppo vincitore), seguiti dai nodi
liberi. L’elemento `cliques` (nome ereditato da
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md))
elenca gli indici dei membri di ciascun segmento.

Quando nessun arco supera la soglia, `.mf2_find_segments()` restituisce
un solo segmento con tutti i nodi, come
[`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md).

``` r

gruppo <- moneca:::.mf2_merge(archi, adj, n)
gruppo
#> [1] 1 1 3 3 3 3 3
seg1$membership
#> A B C D E F G 
#> 1 1 2 2 2 2 2 
#> Levels: 1 2
seg1$cliques
#> [[1]]
#> [1] 1 2
#> 
#> [[2]]
#> [1] 3 4 5 6 7

# Nessun arco sopra la soglia: un solo segmento
w_vuota <- w
w_vuota[] <- NA
moneca:::.mf2_find_segments(w_vuota, cut.off = 1)$cliques
#> [[1]]
#> [1] 1 2 3 4 5 6 7
```

Nell’esempio il gruppo 1 ({A, B}) e il gruppo 3 ({C, …, G}) diventano i
segmenti 1 e 2.

### 3.10 Livelli successivi

Terminato un livello, la tabella si aggrega per segmenti con
`.mf2_segment_matrix()`. La riga e la colonna dei totali formano un
gruppo a sé (`length(membership) + 1`), quindi restano l’ultima riga e
colonna della tabella aggregata;
[`rowsum()`](https://rdrr.io/r/base/rowsum.html) ordina i gruppi per
valore, cioè per numero di segmento.

``` r

mostra(".mf2_segment_matrix")
function (mx, segments) 
{
    if (inherits(mx, "sparseMatrix")) {
        return(segment_matrix_sparse(mx, segments))
    }
    groups <- c(segments$membership, length(segments$membership) + 1)
    mx_r <- rowsum(mx, groups)
    t(rowsum(t(mx_r), groups))
}
```

``` r

mx2 <- moneca:::.mf2_segment_matrix(mx, seg1)
mx2
#>     1    2    8
#> 1 372   66  438
#> 2  66 1522 1588
#> 8 438 1588 2026
```

Il secondo livello ripete pesi, rete, archi e fusione sulla tabella
aggregata. La regola di arresto è quella di
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md):
il controllo “un solo segmento” si esegue dopo ogni livello a partire
dal secondo. Se il primo livello produce un solo segmento, il secondo
livello viene comunque calcolato (su una tabella 2 × 2 senza archi) e il
ciclo si ferma subito dopo: per questo `mat.list` ha un elemento in più
rispetto a
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md),
che si ferma già al primo livello.

Il percorso completo si può ricostruire con le funzioni interne, come fa
la sezione 6.4 di
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
senza riduzione della densità:

``` r

livello <- function(m) {
  moneca:::.mf2_find_segments(moneca:::weight_matrix_nogc(m, 1), 1)
}
segment.levels <- 3
mat_list <- list(mx)
segs <- livello(mx)
mx_g <- moneca:::.mf2_segment_matrix(mx, segs)
mat_list[[2]] <- mx_g
out_put <- list(list(segments = segs, mat = mx_g))
for (i in 2:segment.levels) {
  segs <- livello(mx_g)
  mx_g <- moneca:::.mf2_segment_matrix(mx_g, segs)
  mat_list[[i + 1]] <- mx_g
  out_put[[i]] <- list(segments = segs, mat = mx_g)
  if (length(segs$cliques) <= 1) break
}
length(out_put)
#> [1] 2
lapply(out_put, function(o) o$segments$cliques)
#> [[1]]
#> [[1]][[1]]
#> [1] 1 2
#> 
#> [[1]][[2]]
#> [1] 3 4 5 6 7
#> 
#> 
#> [[2]]
#> [[2]][[1]]
#> [1] 1 2
```

Al secondo livello le due unità (il segmento {A, B} e il segmento di
cinque categorie) sono collegate e si uniscono in un solo segmento: il
ciclo si ferma dopo due livelli e `mat.list` ha tre elementi.

### 3.11 Costruzione di `segment.list`

I segmenti di ogni livello sono espressi negli indici delle unità del
livello precedente. `.mf2_create_segments()` li riporta agli indici
delle categorie originali applicando `.mf2_level_down()` dal livello
corrente fino al primo:

``` r

mostra(".mf2_level_down")
function (level_current, level_below) 
{
    level_current <- level_current[lengths(level_current) > 1]
    ud <- list()
    for (i in seq_along(level_current)) {
        ud[[i]] <- unlist(level_below[level_current[[i]]])
    }
    ud
}
mostra(".mf2_create_segments")
function (out_put, mx, segment.levels) 
{
    seg_list <- list()
    seg_list[[1]] <- as.list(1:(nrow(mx) - 1))
    level_current <- out_put[[1]]$segments$cliques
    seg_list[[2]] <- level_current[lengths(level_current) > 1]
    actual_levels <- min(segment.levels, length(out_put))
    if (actual_levels > 1) {
        for (n in 2:actual_levels) {
            level_current <- out_put[[n]]$segments$cliques
            for (below in (n - 1):1) {
                level_current <- .mf2_level_down(level_current, out_put[[below]]$segments$cliques)
            }
            if (length(level_current) > 0) {
                seg_list[[n + 1]] <- level_current
            }
        }
    }
    seg_list
}
```

- `segment.list[[1]]` contiene ogni categoria come unità a sé;
- `segment.list[[2]]` contiene i segmenti del primo livello con più di
  un membro;
- per i livelli successivi, a ogni passo di riproiezione
  `.mf2_level_down()` esclude i segmenti con un solo membro, poi
  sostituisce ogni indice con i membri dell’unità corrispondente del
  livello inferiore. Un livello senza segmenti con più membri non viene
  aggiunto.

``` r

seg_list <- moneca:::.mf2_create_segments(out_put, mx, segment.levels)
seg_list
#> [[1]]
#> [[1]][[1]]
#> [1] 1
#> 
#> [[1]][[2]]
#> [1] 2
#> 
#> [[1]][[3]]
#> [1] 3
#> 
#> [[1]][[4]]
#> [1] 4
#> 
#> [[1]][[5]]
#> [1] 5
#> 
#> [[1]][[6]]
#> [1] 6
#> 
#> [[1]][[7]]
#> [1] 7
#> 
#> 
#> [[2]]
#> [[2]][[1]]
#> [1] 1 2
#> 
#> [[2]][[2]]
#> [1] 3 4 5 6 7
#> 
#> 
#> [[3]]
#> [[3]][[1]]
#> [1] 1 2 3 4 5 6 7

risultato <- moneca_fast2(mx, segment.levels = 3)
stopifnot(
  identical(seg_list, risultato$segment.list),
  identical(mat_list, risultato$mat.list)
)
```

### 3.12 Oggetto restituito

``` r

names(risultato)
#> [1] "segment.list"         "mat.list"             "small.cell.reduction"
#> [4] "margins_added"        "density_reduction"    "symmetric_method"
class(risultato)
#> [1] "moneca"
```

L’oggetto ha classe `"moneca"` e contiene `segment.list`, `mat.list`,
`small.cell.reduction`, `margins_added`, `density_reduction` e
`symmetric_method`. A differenza di
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
non contiene `segment_metadata`: le funzioni a valle lo calcolano quando
serve con
[`moneca_segments()`](https://gmontaletti.github.io/MONECA/reference/moneca_segments.md),
come per gli oggetti di
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md).

Il confronto con l’implementazione di riferimento, sull’esempio e su una
tabella sintetica di 12 categorie:

``` r

riferimento <- silenzioso(moneca(mx, segment.levels = 3))
stopifnot(
  identical(risultato$segment.list, riferimento$segment.list),
  identical(risultato$mat.list, riferimento$mat.list)
)

mx12 <- generate_mobility_data(n_classes = 12, seed = 11)
stopifnot(
  identical(moneca_fast2(mx12)$segment.list,
            silenzioso(moneca(mx12))$segment.list),
  identical(moneca_fast2(mx12)$mat.list, silenzioso(moneca(mx12))$mat.list)
)

# moneca_fast() con i valori predefiniti: stessi segmenti, più elementi
veloce <- silenzioso(moneca_fast(mx))
setdiff(names(veloce), names(risultato))
#> [1] "segment_metadata"
c(moneca = length(riferimento$mat.list),
  moneca_fast2 = length(risultato$mat.list),
  moneca_fast = length(veloce$mat.list))
#>       moneca moneca_fast2  moneca_fast 
#>            3            3            3
```

Nell’esempio il segmento unico compare al secondo livello: le tre
funzioni restituiscono `mat.list` della stessa lunghezza. La differenza
di lunghezza riguarda solo il caso in cui il segmento unico compare già
al primo livello (paragrafo 3.10).

## 4. Costo computazionale

Per livello, con *n* categorie ed *E* archi sopra la soglia:

- pesi e adiacenza: operazioni vettoriali su matrici *n* × *n*;
- ordinamento degli archi: O(*E* log *E*);
- ciclo di fusione: per ogni arco tra due insiemi distinti il test
  esamina \|*A*\| · \|*B*\| coppie; un arco interno a un gruppo costa
  O(1).

[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
aggiunge l’elenco delle cliques della rete e, per ogni test, la ricerca
di una clique che contenga l’insieme candidato. Il numero di cliques
cresce in modo esponenziale con la densità della rete: in una rete
completa di *n* nodi le cliques (escluso l’insieme vuoto) sono 2^(*n*) −
1.

``` r

vapply(c(6, 10, 14), function(k) {
  length(igraph::cliques(igraph::make_full_graph(k)))
}, numeric(1))
#> [1]    63  1023 16383
```

Il confronto dei tempi su tabelle sintetiche di dimensione crescente usa
[`generate_mobility_data()`](https://gmontaletti.github.io/MONECA/reference/generate_mobility_data.md),
che produce reti poco dense; i valori dipendono dalla macchina e non
sono riportati nel testo. Anche su queste reti
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
paga, oltre all’elenco delle cliques, la chiamata
[`gc()`](https://rdrr.io/r/base/gc.html) di
[`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md)
a ogni livello.

``` r

dimensioni <- c(10, 30, 60, 100)
tempi <- do.call(rbind, lapply(dimensioni, function(k) {
  m <- generate_mobility_data(n_classes = k, seed = 7)
  wk <- weight.matrix(m)
  wk[is.na(wk)] <- 0
  gk <- moneca:::moneca_graph_from_adjacency(
    adjmatrix = wk, mode = "undirected", weighted = TRUE, diag = FALSE
  )
  t_ref <- system.time(ref <- silenzioso(moneca(m)))[["elapsed"]]
  t_f2 <- system.time(f2 <- moneca_fast2(m))[["elapsed"]]
  stopifnot(identical(ref$segment.list, f2$segment.list))
  data.frame(
    categorie = k,
    cliques_livello_1 = length(moneca:::moneca_cliques(gk)),
    moneca_s = t_ref,
    moneca_fast2_s = t_f2
  )
}))
knitr::kable(tempi, digits = 3,
             caption = "Tempi di esecuzione in secondi (segment.levels = 3)")
```

| categorie | cliques_livello_1 | moneca_s | moneca_fast2_s |
|----------:|------------------:|---------:|---------------:|
|        10 |                35 |    0.446 |          0.001 |
|        30 |               119 |    0.485 |          0.001 |
|        60 |               313 |    0.723 |          0.001 |
|       100 |               943 |    3.155 |          0.003 |

Tempi di esecuzione in secondi (segment.levels = 3) {.table}

Sulle tabelle reali la rete è molto più densa e l’elenco delle cliques
diventa impraticabile già con poche decine di categorie. Le misure fatte
sulle tabelle in `inst/extdata` (impostazioni predefinite, limite di
memoria di 32 GB), con moneca 1.9.0 per
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) e
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
e con moneca 1.9.2 per
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md),
danno questi risultati:

- professioni (127 categorie):
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  e
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  superano il limite dopo circa 33 secondi;
- gruppi ATECO (286 categorie):
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  e
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
  superano il limite dopo circa 50 secondi;
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  termina in circa 13 millisecondi sulla matrice densa e in 4
  millisecondi su quella sparsa, con un picco di circa 0,26 GB;
- divisione ATECO × professione (7.967 categorie):
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  supera il limite già sulla sottomatrice delle 50 categorie maggiori,
  `moneca_fast(use.sparse = TRUE)` su quella delle 100 maggiori e sulla
  matrice completa;
  [`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
  segmenta la matrice completa in circa 0,22 secondi con un picco di
  0,32 GB in forma sparsa (0,12 secondi con `symmetric_method = "min"`)
  e in circa 2,6 secondi con 2,1 GB in forma densa. Con il ciclo di
  fusione compilato (1.9.1) e il calcolo compilato dei pesi (1.9.2) il
  percorso sparso è più veloce di quello denso su tutte le sottomatrici
  misurate da 250 categorie in su; a 50 categorie i due percorsi
  impiegano circa un millisecondo (con la 1.9.0, senza codice compilato,
  i due percorsi si equivalevano solo intorno alle 8.000 categorie).
  L’impronta di lavoro, cioè il picco meno la memoria dopo il
  caricamento dei dati, è di circa 0,05 GB contro 1,4 GB.

Il costo di
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
è proporzionale al numero di test di fusione, quello di
[`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) e
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
al numero di cliques: sulle tabelle reali con più di qualche decina di
categorie solo
[`moneca_fast2()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast2.md)
è praticabile.

## 5. Parità e opzioni

| Opzione | Effetto | Parità |
|:---|:---|:---|
| valori predefiniti | `has_margins = TRUE`, `reduce_density = FALSE`, `symmetric_method = "sum"` | `segment.list` e `mat.list` identici a [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) |
| `use_maximal_cliques` | nessuno: non si elencano cliques | identico a [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) con `TRUE` e con `FALSE` |
| `mode`, `delete.upper.tri` | nessuno, come in [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md), che non li passa a [`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md) | identico a [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) |
| `has_margins = FALSE` o `"auto"` | aggiunge i totali (sempre o se non riconosciuti) | uguale a [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md) sulla matrice con i totali aggiunti |
| `symmetric_method = "min"` | pesi `2 * pmin(w, t(w))` | uguale a `moneca_fast(symmetric_method = "min")` |
| `reduce_density = TRUE` o `"auto"` | topologia dalla matrice ridotta, `mat.list` dai conteggi originali | uguale alle opzioni corrispondenti di [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md) |
| `auto_tune = TRUE` | pesi da [`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md) con `small.cell.reduction` scelto a ogni livello | uguale a `moneca(auto_tune = TRUE)` dallo stesso seme, salvo `tune_method = "performance"` |

Gli argomenti `max.clique.size`, `use.sparse`, `min.density`, `isolates`
e `progress` di
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md)
non sono disponibili; per queste esigenze si usa
[`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md),
che però elenca le cliques ed è praticabile solo su tabelle piccole
(paragrafo 4). Le matrici sparse del pacchetto Matrix sono accettate
dalla versione 1.9.0; con esse non sono disponibili `cut.off < 0`,
`auto_tune` e `reduce_density`.

## 6. Verifiche nel pacchetto

Il file `tests/testthat/test-22-moneca-fast2-equivalence.R` verifica in
modo sistematico le affermazioni di questo documento:

- `weight_matrix_nogc()` identico a
  [`weight.matrix()`](https://gmontaletti.github.io/MONECA/reference/weight.matrix.md)
  su una griglia di argomenti, con `NaN` e `Inf` da margini nulli o
  incoerenti;
- adiacenza e archi ordinati nei casi limite (peso uguale alla soglia,
  `Inf`, `NaN`), regola del vincitore, segmenti di un livello identici a
  [`find.segments()`](https://gmontaletti.github.io/MONECA/reference/find.segments.md)
  con pesi in parità;
- `segment.list` e `mat.list` identici a
  [`moneca()`](https://gmontaletti.github.io/MONECA/reference/moneca.md)
  su griglie di tabelle sintetiche (fino a 60 categorie, con tutte le
  cliques o con le massimali), su tabelle costruite a mano e sulla
  tabella reale di 127 professioni;
- opzioni condivise con
  [`moneca_fast()`](https://gmontaletti.github.io/MONECA/reference/moneca_fast.md),
  struttura dell’oggetto, funzioni a valle e validazione dell’input.

I confronti tra valori discreti (segmenti) usano `expect_identical()`,
quelli tra valori reali `expect_equal()` con tolleranza.
