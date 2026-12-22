# Tests, Aufruf aus dem Repo-Verzeichnis: Rscript tests/test_klassen_tail.R
source("R/klassen_tail.R"); ok <- function(x, was) { stopifnot(isTRUE(x)); cat("ok:", was, "\n") }
set.seed(1)
# optimale Klassen gegen vollständige Suche
r <- round(rlnorm(14, 12, 1)); e <- classes_optimal(r, 3, .5, 1, 5000); s <- sort(r); w <- 1 / s
v <- function(g) sum(tapply(seq_along(s), g, function(i) sum(w[i] * (s[i] - weighted.mean(s[i], w[i]))^2)))
best <- min(combn(2:14, 2, function(i) v(findInterval(seq_along(s), i))))
ok(all.equal(v(findInterval(s, e)), best), "classes_optimal findet das Minimum (vollständige Suche)")
ok(all.equal(attr(e, "loss")[3], best), "gemeldeter Verlust stimmt")
b <- classes_volume(rlnorm(5000, 12, 1) -> x, 5); vol <- tapply(x, findInterval(x, b), sum)
ok(max(vol) / min(vol) < 1.1, "classes_volume: gleiches Volumen")
# Satz 2: Faustformel minimiert A^2 / (12 K^2) + K cv^2 / n
f <- function(K) log(100)^2 / (12 * K^2) + K * 1.3^2 / 150
ok(abs(optimize(f, c(1, 50))$minimum - number_of_classes(150, 100, 1.3)) < 1e-3, "number_of_classes ist das Minimum")
# Satz 4: geschlossene Formel
k <- .95; N <- 34; ok(all.equal(tail_value(50, 17, k), 1 / (1 - k) - k * (1 - k^N) / (N * (1 - k)^2)), "tail_value: geschlossene Formel")
# Satz 5: gleiche Zusammensetzung, dann ist die Summe des nächsten Jahres unabhängig von den Klassen
rows <- data.frame(id = 1:500, cal = 1, d = 2, R = rlnorm(500, 12, 1), Z = rexp(500, 1e-4), X = 0); cl <- data.frame(id = 1:500, d = 1, R = rows$R)
a <- vapply(c(1, 4, 9), function(K) sum(be_per_claim(sicr_be(rows, classes_volume(rows$R, K), 3, 3), cl)), 0)
ok(max(abs(a / sum(rows$Z) - 1)) < 1e-12, "Gesamtsumme hängt bei gleicher Zusammensetzung nicht an den Klassen")
if (requireNamespace("sicr", quietly = TRUE)) {
   source("analyse/daten.R"); alle <- current_claims(ecd, last, first)
   v <- be_per_claim(sicr_be(rows <- pool_rows(ecd, years), rc_vig, 17, 50, growth), alle) * level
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
