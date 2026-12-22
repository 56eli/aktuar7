# Wie gut trennt start_of_tail_table()? Welt "linear": ab Jahr 13 ist die Zahlung je Reserve stabil, davor höher,
# ab Jahr 17 fällt sie linear. Größe wie Beispieldaten (m = 20) und vierfach (m = 80).
# bestanden, abgelehnt, nicht_pruefbar: Anteile an allen Beständen (tail_ok TRUE, FALSE, NA).
# abweichung: wahre Zahlung je Reserve im Jahr s gegen die Jahre danach (durch den Tailfaktor geteilt) minus 1, ohne Zufall.
source("R/klassen_tail.R"); source("analyse/welt.R"); library(parallel); W <- welt("linear"); N <- 150; S <- 4:20
set.seed(1); g <- bestand(W, 2000)$rows; g <- g[g$R >= 1 & g$d <= 50, ]
wahr <- vapply(S, function(s) { q <- W$pay[g$d] / tail_f(g$d, s, 50); nach <- g$d > s
   W$pay[s] / weighted.mean(q[nach], g$R[nach]) - 1 }, 0)
x <- do.call(rbind, lapply(c(20, 80), function(m) {
   z <- do.call(rbind, mclapply(seq_len(N), function(i) { set.seed(9e5 + i); r <- bestand(W, m)$rows
      suppressWarnings(start_of_tail_table(r, classes_optimal(r$R, 7), 50, S))$tail_ok }, mc.cores = detectCores()))
   data.frame(m, s = S, abweichung = wahr, bestanden = colMeans(!is.na(z) & z), abgelehnt = colMeans(!is.na(z) & !z), nicht_pruefbar = colMeans(is.na(z))) }))
print(x, digits = 2); write.csv(x, "analyse/ergebnisse/tailpruefung.csv", row.names = FALSE)
