# Die Regeln des Papers auf den Beispieldaten: K, Klassengrenzen, Tailbeginn und ihre Wirkung.
source("analyse/daten.R"); set.seed(1); B <- 300
o <- rows[rows$R >= 1, ]
n <- sum(o$d <= 16) / 15; q <- quantile(o$R, c(.05, .95))
kf <- number_of_classes(n, q[2] / q[1], c(1, 1.5, 2)); cat("n =", n, " Spanne =", q[2] / q[1], " K bei cv 1 / 1,5 / 2:", kf, "\n")
opt <- lapply(5:9, function(K) classes_optimal(o$R, K)); print(lapply(opt, function(x) round(as.numeric(x), -3)))
# Faustformel, dann so lange eine Klasse weniger, bis die oberste Klasse im Tail mindestens 5 verschiedene Schäden hat
kl <- function(K) c(1, round(as.numeric(classes_optimal(o$R, K))[-1], -4) + 1)
oben <- do.call(rbind, lapply(5:9, function(K) data.frame(K, s10 = top_class_claims(rows, kl(K), 10, 50), s13 = top_class_claims(rows, kl(K), 13, 50),
   s17 = top_class_claims(rows, kl(K), 17, 50)))); print(oben); write.csv(oben, "analyse/ergebnisse/oberste_klasse.csv", row.names = FALSE)
K <- round(kf[1]); while (top_class_claims(rows, kl(K), 13, 50) < 5) K <- K - 1
neu <- kl(K); print(neu)
tab <- start_of_tail_table(rows, neu, 50); print(tab, digits = 2)
write.csv(tab, "analyse/ergebnisse/tailbeginn.csv", row.names = FALSE)
W <- replicate(B, claim_weights(rows_alle)); offen <- claims$R > 0; top <- claims$R >= quantile(claims$R[offen], .9)
cfg <- list("Vignette (5 Klassen, s = 17, T = 50)" = list(rc_vig, 17, 50), "neue Klassen" = list(neu, 17, 50),
            "neue Klassen, s = 10" = list(neu, 10, 50), "neue Klassen, s = 13" = list(neu, 13, 50),
            "Vignette, T = 60" = list(rc_vig, 17, 60),
            "neue Klassen, s = 10, T = 60" = list(neu, 10, 60), "neue Klassen, s = 10, T = 70" = list(neu, 10, 70),
            "Vignette, Sonderschäden in den Pools" = list(rc_vig, 17, 50, TRUE), "neue Klassen, s = 13, Sonderschäden in den Pools" = list(neu, 13, 50, TRUE),
            "Vignette, T = 60, Sonderschäden in den Pools" = list(rc_vig, 17, 60, TRUE))
raus <- as.numeric(!rows_alle$id %in% special)       # Gewicht 0 = nicht im Pool
be <- function(x, w = rep(1, nrow(rows_alle))) { if (length(x) == 3) w <- w * raus
   v <- be_per_claim(sicr_be(rows_alle, x[[1]], x[[2]], x[[3]], growth, w), claims) * level / 1e6; c(sum(v), sum(v[top])) }
bs <- mclapply(cfg, function(x) apply(W, 2, function(w) be(x, w)), mc.cores = detectCores())
res <- do.call(rbind, lapply(names(cfg), function(k) { v <- be(cfg[[k]]); d <- bs[[k]][1, ] - bs[[1]][1, ]
   data.frame(variante = k, be = v[1], se = sd(bs[[k]][1, ]), gross = v[2], se_gross = sd(bs[[k]][2, ]), diff = v[1] - be(cfg[[1]])[1], se_diff = sd(d)) }))
print(res, digits = 3); write.csv(res, "analyse/ergebnisse/empfehlung.csv", row.names = FALSE)
print(table(cut(rows$d, c(1, 9, 16, 60)), findInterval(rows$R, neu)))
