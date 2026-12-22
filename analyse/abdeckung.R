# Wie oft hält die 95-%-Untergrenze für T? Welt "linear", das wahre Tailende ist also 50.
source("R/klassen_tail.R"); source("analyse/welt.R"); library(parallel); W <- welt("linear"); N <- 400
x <- do.call(rbind, lapply(c(10, 20, 40), function(m) {
   u <- unlist(mclapply(seq_len(N), function(i) { set.seed(5e5 + 1000 * m + i); end_of_tail_evidence(bestand(W, m)$rows, 17, B = 500)$lower }, mc.cores = detectCores()))
   p <- mean(u <= 50); data.frame(m, bestaende = N, abdeckung = p, se = sqrt(p * (1 - p) / N)) }))
print(x); write.csv(x, "analyse/ergebnisse/abdeckung.csv", row.names = FALSE)
