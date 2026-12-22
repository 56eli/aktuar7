# Tailende: was die Daten sagen und wie stark der Tailwert an T hängt.
source("analyse/daten.R"); set.seed(1)
# 1. Zahlung je Reserve nach Entwicklungsjahr, zwei Poolzeiträume
b <- c(1, 2, 3, 4, 5, 6, 7, 8, 10, 12, 14, 16, 18, 20, 23, 26, 30, 35, 40, 54)
quote <- do.call(rbind, lapply(list(2014:2023, 1990:2023), function(j) {
   r <- pool_rows(ecd, j); r <- r[r$R >= 1 & !r$id %in% special, ]; g <- cut(r$d, b)
   ids <- unique(r$id); i <- match(r$id, ids); n <- length(ids)
   M <- replicate(400, { w <- tabulate(sample.int(n, n, TRUE), n)[i]; tapply(w * r$Z, g, sum) / tapply(w * r$R, g, sum) })
   data.frame(jahre = paste(range(j), collapse = "-"), d = c(tapply(r$d, g, mean)), zeilen = c(table(g)),
              quote = c(tapply(r$Z, g, sum) / tapply(r$R, g, sum)), lo = apply(M, 1, quantile, .025, na.rm = TRUE), hi = apply(M, 1, quantile, .975, na.rm = TRUE)) }))
write.csv(quote, "analyse/ergebnisse/quote.csv", row.names = FALSE)
# 2. Nullstelle der Quote
ev <- do.call(rbind, lapply(list(2014:2023, 1990:2023), function(j) do.call(rbind, lapply(c(10, 13, 17, 20), function(s) {
   r <- pool_rows(ecd, j); r <- r[!r$id %in% special, ]; e <- end_of_tail_evidence(r, s, 10000)
   data.frame(jahre = paste(range(j), collapse = "-"), s, T = e$estimate, unten95 = e$lower) }))))
write.csv(ev, "analyse/ergebnisse/tailende_daten.csv", row.names = FALSE); print(ev)
# 3. Satz 5: Wie stark hängt der Tailwert an T?
t <- rows[rows$d >= 17 & rows$d <= 50 & rows$R >= 1 & !rows$id %in% special, ]; kap <- sum(t$X) / sum(t$R)
Ts <- c(40, 50, 60, 70, 80, 100)
w <- data.frame(T = Ts, real = tail_value(Ts, 17, kap), mit_inflation = tail_value(Ts, 17, kap * growth),
                hochskalierung = vapply(Ts, function(T) max(1 / tail_f(17:min(T, max(rows$d)), 17, T)), 0))
cat("kappa =", kap, "\n"); print(w); write.csv(cbind(kappa = kap, w), "analyse/ergebnisse/tailwert.csv", row.names = FALSE)
cl <- ecd[ecd$Calendar_year == last & ecd$Ind_cl_reserve > 0, ]; cat("ältester offener Schaden mit Reserve (alle Anfalljahre):", max(cl$Dev_year_since_large), "\n")
