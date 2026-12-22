# Wie oft besteht ein Tailbeginn die Prüfung start_of_tail_table()? Welt "linear": ab Jahr 12 ist die Zahlung je Reserve stabil,
# ab Jahr 17 fällt sie linear. Größe wie Beispieldaten (m = 20) und vierfach (m = 80).
source("R/klassen_tail.R"); source("analyse/welt.R"); library(parallel); W <- welt("linear"); N <- 150
x <- do.call(rbind, lapply(c(20, 80), function(m) {
   z <- do.call(rbind, mclapply(seq_len(N), function(i) { set.seed(9e5 + i); r <- bestand(W, m)$rows
      suppressWarnings(start_of_tail_table(r, classes_optimal(r$R, 7), 50))$tail_ok }, mc.cores = detectCores()))
   data.frame(m, s = 4:20, bestanden = colMeans(z, na.rm = TRUE)) }))
print(round(xtabs(bestanden ~ m + s, x), 2)); write.csv(x, "analyse/ergebnisse/tailpruefung.csv", row.names = FALSE)
