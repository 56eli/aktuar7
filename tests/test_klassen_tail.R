# Tests, Aufruf aus dem Repo-Verzeichnis: Rscript tests/test_klassen_tail.R
source("R/klassen_tail.R"); ok <- function(x, was) { stopifnot(isTRUE(x)); cat("ok:", was, "\n") }
set.seed(1)
# optimale Klassen gegen vollständige Suche
r <- round(rlnorm(14, 12, 1)); e <- classes_optimal(r, 3, .5, 1, 5000); s <- sort(r); w <- 1 / s
v <- function(g) sum(tapply(seq_along(s), g, function(i) sum(w[i] * (s[i] - weighted.mean(s[i], w[i]))^2)))
best <- min(combn(2:14, 2, function(i) v(findInterval(seq_along(s), i))))
ok(all.equal(v(findInterval(s, e)), best), "classes_optimal findet das Minimum (vollständige Suche)")
ok(all.equal(attr(e, "loss")[3], best), "gemeldeter Verlust stimmt")
e <- classes_optimal(r, 3, .5, 1, 5000, plain_mean = TRUE); v2 <- function(g) sum(tapply(seq_along(s), g, function(i) sum(w[i] * (s[i] - mean(s[i]))^2)))
ok(all.equal(v2(findInterval(s, e)), min(combn(2:14, 2, function(i) v2(findInterval(seq_along(s), i))))), "plain_mean = TRUE: ebenso")
b <- classes_volume(rlnorm(5000, 12, 1) -> x, 5); vol <- tapply(x, findInterval(x, b), sum)
ok(max(vol) / min(vol) < 1.1, "classes_volume: gleiches Volumen")
# Satz 3: Faustformel minimiert A^2 / (12 K^2) + K cv^2 / n
f <- function(K) log(100)^2 / (12 * K^2) + K * 1.3^2 / 150
ok(abs(optimize(f, c(1, 50))$minimum - number_of_classes(150, 100, 1.3)) < 1e-3, "number_of_classes ist das Minimum")
# Satz 5: geschlossene Formel
k <- .95; N <- 34; ok(all.equal(tail_value(50, 17, k), 1 / (1 - k) - k * (1 - k^N) / (N * (1 - k)^2)), "tail_value: geschlossene Formel")
# Satz 1: gleiche Zusammensetzung, dann ist die Summe des nächsten Jahres unabhängig von den Klassen
rows <- data.frame(id = 1:500, cal = 1, d = 2, R = rlnorm(500, 12, 1), Z = rexp(500, 1e-4), X = 0); cl <- data.frame(id = 1:500, d = 1, R = rows$R)
a <- vapply(c(1, 4, 9), function(K) sum(be_per_claim(sicr_be(rows, classes_volume(rows$R, K), 3, 3), cl)), 0)
ok(max(abs(a / sum(rows$Z) - 1)) < 1e-12, "Gesamtsumme hängt bei gleicher Zusammensetzung nicht an den Klassen")
# Eingaben und Hilfsfunktionen
fehler <- function(x) inherits(try(x, silent = TRUE), "try-error")
ok(fehler(classes_volume(c(0, 0), 3)) && fehler(classes_count(0, 3)) && fehler(classes_optimal(0, 3)) && fehler(classes_optimal(x, 2.5)), "unbrauchbare Eingaben brechen ab")
ok(inherits(tryCatch(classes_optimal(x[1:50], 5, min_n = 20), warning = identity), "warning"), "classes_optimal warnt bei weniger Klassen als verlangt")
e <- data.frame(Claim_id = c("a", "b", "b"), Calendar_year = 2020:2022, Dev_year_since_large = 2:4, Ind_entry_cl_reserve = 5, Ind_cl_payment_cal = 1, Ind_cl_reserve = 5)
ok(identical(pool_rows(e, 2020:2022, "a")$id, c("b", "b")) && nrow(pool_rows(e, 2020:2022)) == 3, "pool_rows: exclude")
ok(top_class_claims(pool_rows(e, 2020:2022), c(1, 5), 3, 50) == 1 && top_class_claims(pool_rows(e, 2020:2022), c(1, 6), 3, 50) == 0, "top_class_claims zählt Schäden, nicht Zeilen")
set.seed(2); q <- data.frame(id = 1:4000, cal = 1, d = rep(2:9, 500), R = 100, X = 100); q$Z <- ifelse(q$d == 6, 30, 10) * tail_f(q$d, 2, 1000) * runif(4000, .9, 1.1)
z <- start_of_tail_table(q, 1, 1000, 4:8); ok(identical(z$tail_ok, c(FALSE, FALSE, FALSE, TRUE, TRUE)), "tail_ok: ein abweichendes Jahr sperrt den Tailbeginn davor")
# zwei Klassen weichen im Jahr 6 entgegengesetzt ab, die Summe über beide nicht
set.seed(3); q <- data.frame(id = 1:8000, d = rep(2:9, 1000), R = rep(c(100, 1000), each = 4000)); q$Z <- .1 * q$R * runif(8000, .5, 1.5) * tail_f(q$d, 2, 1000)
i <- q$d == 6; q$Z[i] <- q$Z[i] * ifelse(q$R[i] == 100, 6, .5); z <- start_of_tail_table(q, c(1, 500), 1000, 4:8)
ok(abs(z$pooled[3]) < .05 && !any(z$tail_ok[1:3]), "tail_ok: Abweichungen der Klassen heben sich nicht auf")
z2 <- suppressWarnings(start_of_tail_table(q, c(1, 500), 1000, 4:20)); ok(identical(z2$tail_ok[1:5], z$tail_ok) && all(is.na(z2$tail_ok[6:17])), "Jahre ohne Daten sind NA und ändern die früheren nicht")
ok(inherits(tryCatch(start_of_tail_table(q, c(1, 500), 1000, 4:20), warning = identity), "warning"), "start_of_tail_table warnt bei Jahren ohne Daten")
# nicht prüfbare Klassen: gemeldet, NA statt TRUE, aber ein Verstoß der übrigen Klassen bleibt FALSE
q <- data.frame(id = 1:8000, d = rep(2:9, 1000), R = rep(c(100, 1000), each = 4000)); q$Z <- .1 * q$R * rep(c(.5, 1.5), each = 8) * tail_f(q$d, 2, 1000)      # Jahresmittel exakt gleich
stt <- function(q, rc = c(1, 500)) suppressWarnings(start_of_tail_table(q, rc, 1000, 4:8)); oben <- q$R == 1000
z <- stt(q); ok(all(z$unchecked == "") && all(z$tail_ok), "alle Klassen prüfbar: tail_ok = TRUE, unchecked leer")
z <- stt(q[!(oben & q$d > 6), ]); ok(identical(z$unchecked, c("", "", "2", "2", "2")) && identical(z$tail_ok, c(TRUE, TRUE, NA, NA, NA)), "oberste Klasse ohne spätere Zeilen oder mit leerem Tailpool: NA")
q2 <- q; q2$Z[oben & q$d > 6] <- 0; z <- stt(q2); ok(z$unchecked[3] == "2" && !isTRUE(z$tail_ok[3]) && all(z$unchecked[4:5] == "") && all(z$tail_ok[4:5]), "Klasse zahlt später nicht mehr: nicht prüfbar; zahlt sie auch im Jahr nicht: prüfbar")
z <- stt(q[!(oben & q$d == 6), ]); ok(z$unchecked[3] == "" && isTRUE(z$tail_ok[3]), "nur der eigene Pool ist leer: kein Hindernis für den Tail")
q2 <- q[!(oben & q$d > 5), ]; i <- q2$d == 6; q2$Z[i] <- 6 * q2$Z[i]; z <- stt(q2); ok(z$unchecked[3] == "2" && identical(z$tail_ok[3], FALSE), "Verstoß einer prüfbaren Klasse bleibt FALSE")
w <- tryCatch(start_of_tail_table(q[!(oben & q$d > 6), ], c(1, 500), 1000, 4:8), warning = conditionMessage); ok(is.character(w) && grepl("Klasse 2 im Jahr 6, 7, 8", w, fixed = TRUE), "Warnung nennt Klasse und Jahre")
# fill: Reihenfolge nächstes Jahr vor dem Tail, dann Tailpool; ein leerer Tailpool bleibt leer
q <- data.frame(id = 1:30, d = rep(c(2, 4, 8), each = 10), R = 100, Z = rep(c(50, 30, 1), each = 10), X = 100); zahl <- function(q, fill) sicr_be(q, 1, 7, 50, fill = fill)$pay[2, 2:7]
tl <- 1 / tail_f(8, 7, 50); ok(all.equal(zahl(q, TRUE), c(50, 50, 30, 30, 30, tl)), "fill: nächstgelegenes Jahr vor dem Tail, nicht der Tailpool")
ok(all.equal(zahl(q, FALSE), c(50, 0, 30, 0, 0, tl)), "ohne fill: leerer Pool zahlt nichts (wie sicr)")
ok(all.equal(zahl(q[q$d == 8, ], TRUE), rep(tl, 6)), "fill: ohne Jahr vor dem Tail der Tailpool")
ok(all(sicr_be(q[q$d < 7, ], 1, 7, 50, fill = TRUE)$pay[2, 7:50] == 0), "fill: leerer Tailpool bleibt leer")
# Tailende mit sehr wenigen Schäden
q <- data.frame(id = 1:4, d = c(17, 18, 20, 25), R = 1e5, Z = c(4e3, 3e3, 2e3, 1e3)); z <- suppressWarnings(end_of_tail_evidence(q, 17, 2000))
ok(is.finite(z$estimate) && !is.na(z$lower), "end_of_tail_evidence bricht bei wenigen Schäden nicht ab")
ok(fehler(end_of_tail_evidence(q[1, ], 17)) && fehler(end_of_tail_evidence(q, 30)), "end_of_tail_evidence: verständlicher Fehler ohne Tailzeilen")
# Abgleich mit sicr. Mit SICR_TEST=pflicht (CI) ist ein fehlendes sicr ein Fehler.
da <- requireNamespace("sicr", quietly = TRUE)
if (!da && Sys.getenv("SICR_TEST") == "pflicht") stop("sicr ist nicht installiert")
if (!da) cat("ÜBERSPRUNGEN: Abgleich mit sicr, das Paket ist nicht installiert\n")
if (da) {
   source("analyse/daten.R"); alle <- current_claims(ecd, last, first)
   v <- be_per_claim(sicr_be(rows <- pool_rows(ecd, years), rc_vig, 17, 50, growth), alle, level)
   l <- generate_claims_list(ecd, first, last); h <- generate_history_per_claim(ecd, "Cl_payment_cal", first, last)
   p <- generate_pools(ecd, rc_vig, years, 17, 50, -Inf, Inf, pool_of_annuities_xmpl)
   arg <- list(large_claims_list = l, first_orig_year = first, last_orig_year = last, pools = p, indices = indices_xmpl, history = h, progress = FALSE, summary = FALSE)
   if ("exact" %in% names(formals(sicr))) {
      y <- rowSums(do.call(sicr, c(arg, n = 1, exact = TRUE))[, , "Claim_payments"])[alle$id]
      ok(max(abs(y - v)) < 1e-3, "sicr_be = aktuar3 sicr(exact = TRUE) je Schaden")
   } else {
      y <- vapply(1:20, function(i) sum(do.call(sicr, c(arg, n = 10, seed = i))[, , "Claim_payments"][l$Claim_id, ]), 0)
      z <- (mean(y) - sum(v)) / (sd(y) / sqrt(20)); cat("sicr 1.1.1:", mean(y) / 1e6, "exakt:", sum(v) / 1e6, "z =", z, "\n")
      ok(abs(z) < 3, "sicr_be passt zur Simulation von sicr 1.1.1")
   }
}
