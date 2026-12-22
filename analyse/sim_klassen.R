# Simulation 1: Anzahl und Einteilung der Klassen. Welt "linear", s = 17 und T = 50 sind also richtig.
source("R/klassen_tail.R"); source("analyse/welt.R"); library(parallel)
W <- welt("linear"); Ks <- c(1, 2, 3, 4, 5, 6, 8, 10, 14, 20); reps <- c(`10` = 200, `20` = 150, `40` = 80, `80` = 30)
ein <- function(i, m) {
   set.seed(1000 * m + i); b <- bestand(W, m); r <- b$rows$R
   out <- list()
   opt <- lapply(c(opt0 = 0, opt5 = .5, opt1 = 1), function(l) attr(classes_optimal(r, max(Ks), l, 20), "alle"))
   for (K in Ks) {
      cls <- c(list(volumen = classes_volume(b$claims$R, K), anzahl = classes_count(b$claims$R, K)), lapply(opt, `[[`, K))
      for (g in names(cls)) if (!is.null(cls[[g]])) for (fill in if (g == "opt5") c(FALSE, TRUE) else FALSE) {
         f <- sicr_be(b$rows, cls[[g]], 17, 50, W$growth, fill = fill)
         leer <- mean(f$n[-1, seq_len(15)] == 0)
         out[[length(out) + 1]] <- data.frame(m, K, regel = g, fill, t(fehler(f, b$claims)), leer)
      }
   }
   do.call(rbind, out)
}
x <- do.call(rbind, lapply(c(10, 20, 40, 80), function(m)
   do.call(rbind, mclapply(seq_len(reps[[as.character(m)]]), ein, m = m, mc.cores = detectCores()))))
a <- aggregate(cbind(ges, einzel, gross) ~ m + K + regel + fill, x, rmse)
b <- aggregate(cbind(ges_bias = ges, gross_bias = gross, leer) ~ m + K + regel + fill, x, mean)
write.csv(merge(a, b), "analyse/ergebnisse/sim_klassen.csv", row.names = FALSE)
