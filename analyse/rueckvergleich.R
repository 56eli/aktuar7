# Rückvergleich ohne Zukunftswissen: Stichtage 2003..2018, Pools aus den 10 Jahren davor, Zahlungen der nächsten 5 Jahre.
# Sonderschäden bleiben drin: an den früheren Stichtagen waren sie noch nicht als solche bekannt.
source("analyse/daten.R"); h <- 5
hist <- pool_rows(ecd, 1989:last)
# Erwartete (indexierte) Zahlungen der nächsten h Jahre je Schaden
vor <- function(rc, s, T, r, cl) {
   K <- length(rc) + 1; fit <- sicr_be(r, rc, s, T, 1)
   # Rekursion nur über h Schritte: gleiche Pools, Zahlungen ab Schritt h + 1 auf 0
   v <- numeric(nrow(cl))
   for (d0 in unique(cl$d)) if (d0 < T) {
      i <- cl$d == d0; Vh <- numeric(K)
      for (y in seq(min(T, d0 + h), d0 + 1)) Vh <- fit$pay[, y] + fit$trans[[min(y, s)]] %*% Vh
      v[i] <- Vh[findInterval(cl$R[i], rc) + 1L]
   }
   v
}
ein <- function(t) {
   e <- ecd[ecd$Large_since <= t, ]
   r <- pool_rows(e, (t - 9):t); cl <- current_claims(e, t); z <- hist[hist$cal > t & hist$cal <= t + h, ]
   ist <- rowsum(z$Z, z$id)[, 1][cl$id]; ist[is.na(ist)] <- 0
   op <- cl$R[cl$R > 0]; o <- r$R; alle <- attr(classes_optimal(o, 14, .5), "alle")
   top <- cl$R >= quantile(op, .9)
   cfg <- c(lapply(setNames(1:14, paste0("opt_K", 1:14)), function(K) list(alle[[K]], 17, 50)),
            lapply(setNames(1:14, paste0("vol_K", 1:14)), function(K) list(classes_volume(op, K), 17, 50)),
            lapply(setNames(c(6, 8, 10, 12, 14, 17, 20, 24), paste0("s", c(6, 8, 10, 12, 14, 17, 20, 24))), function(s) list(alle[[6]], s, 50)))
   regeln <- c(names(cfg), "null")       # null: Prognose 0 für jeden Schaden, als Maßstab für abs und sq
   do.call(rbind, lapply(regeln, function(k) { v <- if (k == "null") numeric(nrow(cl)) else vor(cfg[[k]][[1]], cfg[[k]][[2]], cfg[[k]][[3]], r, cl)
      data.frame(t, regel = k, ist = sum(ist), soll = sum(v), ist_top = sum(ist[top]), soll_top = sum(v[top]),
                 abs = sum(abs(v - ist)), sq = sum((v - ist)^2)) }))
}
x <- do.call(rbind, mclapply(2003:2018, ein, mc.cores = detectCores()))
write.csv(x, "analyse/ergebnisse/rueckvergleich.csv", row.names = FALSE)
a <- aggregate(cbind(ist, soll, ist_top, soll_top, abs, sq) ~ regel, x, sum)
print(data.frame(regel = a$regel, summe = a$soll / a$ist - 1, gross = a$soll_top / a$ist_top - 1, abs = a$abs / a$ist, rmse = sqrt(a$sq) / 1e6), digits = 3)
