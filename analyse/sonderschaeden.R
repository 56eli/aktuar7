# Sonderschäden: aus den Pools nehmen oder drin lassen? Künstliche Bestände, die größten 1 % der heutigen Reserven gelten als Sonderschäden.
# Sie sind in beiden Varianten nicht im Bestand; verglichen wird der Best Estimate der übrigen Schäden mit der Wahrheit.
source("R/klassen_tail.R"); source("analyse/welt.R"); library(parallel)
ein <- function(i, m, w) {
   set.seed(7e5 + 1000 * m + i); W <- welt(w); b <- bestand(W, m); cl <- b$claims
   weg <- order(-cl$R)[seq_len(round(.01 * nrow(cl)))]; raus <- b$rows$id %in% cl$id[weg]; rest <- cl[-weg, ]
   rc <- classes_optimal(b$rows$R[!raus], 7)
   f <- function(r) fehler(sicr_be(r, rc, 17, 50, W$growth), rest)
   data.frame(welt = w, m, pools = c("mit", "ohne"), rbind(f(b$rows), f(b$rows[!raus, ])))
}
x <- do.call(rbind, lapply(c("linear", "tod", "dauer"), function(w) do.call(rbind, lapply(c(10, 20, 40), function(m)
   do.call(rbind, mclapply(1:150, ein, m = m, w = w, mc.cores = detectCores()))))))
a <- aggregate(cbind(ges, gross, einzel) ~ pools + m + welt, x, mean); s <- aggregate(cbind(ges, gross) ~ pools + m + welt, x, function(z) sd(z) / sqrt(length(z)))
r <- aggregate(cbind(ges, gross) ~ pools + m + welt, x, rmse)
a <- data.frame(a[c("welt", "m", "pools")], bias = a$ges, se_bias = s$ges, rmse = r$ges, bias_gross = a$gross, se_bias_gross = s$gross, rmse_gross = r$gross, einzel = a$einzel)
print(a, digits = 2); write.csv(a, "analyse/ergebnisse/sonderschaeden.csv", row.names = FALSE)
