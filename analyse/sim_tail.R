# Simulation 2: Tailbeginn s und Tailende T. Klassen fest: 6 optimale Klassen (lambda = 0.5).
source("R/klassen_tail.R"); source("analyse/welt.R"); library(parallel)
S <- c(4, 6, 8, 10, 12, 14, 17, 20, 25, 30, 35, 40); Ts <- c(40, 45, 50, 55, 60, 70, 80, 100)
ein <- function(i, m, w) {
   set.seed(1000 * m + i); W <- welt(w); b <- bestand(W, m)
   cls <- classes_optimal(b$rows$R, 6, .5, 20)
   g <- rbind(data.frame(s = S, T = 50), data.frame(s = 17, T = Ts), data.frame(s = S[S < 40], T = 70))
   g <- unique(g)
   do.call(rbind, Map(function(s, T) {
      f <- sicr_be(b$rows, cls, s, T, W$growth)
      data.frame(welt = w, m, s, T, t(fehler(f, b$claims)))
   }, g$s, g$T))
}
reps <- c(`10` = 160, `20` = 120, `40` = 80)
x <- do.call(rbind, lapply(c("linear", "tod", "dauer"), function(w) do.call(rbind, lapply(c(10, 20, 40), function(m)
   do.call(rbind, mclapply(seq_len(reps[[as.character(m)]]), ein, m = m, w = w, mc.cores = detectCores()))))))
a <- aggregate(cbind(ges, einzel, gross) ~ welt + m + s + T, x, rmse)
b <- aggregate(cbind(ges_bias = ges) ~ welt + m + s + T, x, mean)
write.csv(merge(a, b), "analyse/ergebnisse/sim_tail.csv", row.names = FALSE)
