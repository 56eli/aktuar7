# Beispieldaten: Wie stark hängt der Best Estimate der bekannten Großschäden (Schadenzahlungen, Mio.) an K, s und T?
source("analyse/daten.R"); set.seed(1); B <- 200
W <- replicate(B, claim_weights(rows))
top <- claims$R >= quantile(claims$R[claims$R > 0], .9)
eins <- function(rc, s, T) {
   be <- function(w) { v <- be_per_claim(sicr_be(rows, rc, s, T, growth, w), claims) * level / 1e6; c(sum(v), sum(v[top])) }
   b <- unlist(mclapply(seq_len(B), function(i) be(W[, i])[1], mc.cores = detectCores()))
   x <- be(NULL); data.frame(s, T, be = x[1], gross = x[2], se = sd(b))
}
op <- claims$R[claims$R > 0]; r <- rows$R
kl <- do.call(rbind, lapply(c(1:8, 10, 12, 15, 20), function(K) rbind(
   cbind(K, regel = "volumen", eins(classes_volume(op, K), 17, 50)),
   cbind(K, regel = "opt5", eins(attr(classes_optimal(r, 20, .5), "alle")[[K]], 17, 50)))))
kl <- rbind(kl, cbind(K = 5, regel = "vignette", eins(rc_vig, 17, 50)))
st <- do.call(rbind, lapply(c(5, 7, 9, 11, 13, 15, 17, 19, 21, 24, 27, 30, 35), function(s) eins(rc_vig, s, 50)))
en <- do.call(rbind, lapply(c(36, 38, 40, 42, 45, 48, 50, 52, 55, 60, 65, 70, 80, 90, 100), function(T) eins(rc_vig, 17, T)))
write.csv(kl, "analyse/ergebnisse/bsp_klassen.csv", row.names = FALSE)
write.csv(st, "analyse/ergebnisse/bsp_start.csv", row.names = FALSE)
write.csv(en, "analyse/ergebnisse/bsp_ende.csv", row.names = FALSE)
options(digits = 4); print(kl); print(st); print(en)
