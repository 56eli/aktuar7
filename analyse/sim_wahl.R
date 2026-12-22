# Simulation 3: Auswahlregeln gegen feste Werte. Aufruf: Rscript analyse/sim_wahl.R <welt>
source("R/klassen_tail.R"); source("analyse/welt.R"); library(parallel)

#' Ab wann ist die Zahlung je Reserve stabil? Geprüft und verworfen: nicht besser als ein festes s.
#'
#' Vergleicht für jedes s die Quote Zahlung / (Reserve * Tailfaktor) der Jahre s..s+window-1 mit der aller späteren Jahre.
#' @returns data.frame: s, Quote früh, Quote später, z (Bootstrap über Schäden), ok; Attribut choice = kleinstes s, ab dem
#'   alle ok sind (sonst das letzte s).
start_of_tail_test <- function(rows, end_of_tail, grid = 6:20, window = 3, B = 100, limit = 2) {
   r <- rows[rows$R >= 1 & rows$d <= end_of_tail & rows$d >= min(grid), ]
   ids <- unique(r$id); i <- match(r$id, ids); n <- length(ids)
   W <- cbind(1, matrix(tabulate(sample.int(n, n * B, TRUE) + rep(seq_len(B) - 1L, each = n) * n, n * B), n))
   res <- do.call(rbind, lapply(grid, function(s) {
      f <- r$R * tail_f(r$d, s, end_of_tail)
      q <- function(use) { a <- rowsum(cbind(r$Z, f)[use, ], i[use]); w <- W[as.integer(rownames(a)), ]
         colSums(w * a[, 1]) / colSums(w * a[, 2]) }
      a <- q(r$d >= s & r$d < s + window); b <- q(r$d >= s + window); D <- a - b
      data.frame(s, early = a[1], late = b[1], z = D[1] / sd(D[-1]))
   }))
   res$ok <- abs(res$z) < limit
   good <- rev(cumprod(rev(res$ok))) == 1
   attr(res, "choice") <- if (any(good)) res$s[which(good)[1]] else max(grid)
   res
}


w <- commandArgs(TRUE)[1]; W <- welt(w)
ein <- function(i, m) {
   set.seed(1000 * m + i); b <- bestand(W, m); r <- b$rows; op <- b$claims$R
   # n: verschiedene offene Schäden je Entwicklungsjahr 2..16; spread: 5- bis 95-Prozent-Quantil
   o <- r[r$R >= 1, ]; n <- sum(o$d <= 16) / 15; q <- quantile(o$R, c(.05, .95))
   Kf <- max(3, min(20, round(number_of_classes(n, q[2] / q[1]))))
   neu <- classes_optimal(o$R, Kf, .5, 20); vol6 <- classes_volume(op, 6)
   st <- attr(start_of_tail_test(r, 60), "choice"); ev <- end_of_tail_evidence(r, 17, B = 60)
   Th <- round(min(80, max(45, ev$estimate)))
   cfg <- list(praxis = list(vol6, 17, 50, FALSE), klassen = list(neu, 17, 50, FALSE), klassen_s10 = list(neu, 10, 50, FALSE),
      klassen_stest = list(neu, st, 50, FALSE), ratio = list(neu, 17, 50, TRUE), klassen_s8 = list(neu, 8, 50, FALSE), klassen_s13 = list(neu, 13, 50, FALSE),
      klassen_s25 = list(neu, 25, 50, FALSE), Tdaten = list(neu, 17, Th, FALSE))
   for (T in c(40, 45, 55, 60, 70, 80, 100)) { cfg[[paste0("sicr_T", T)]] <- list(neu, 17, T, FALSE); if (T <= 60) cfg[[paste0("ratio_T", T)]] <- list(neu, 17, T, TRUE) }
   do.call(rbind, lapply(names(cfg), function(k) { x <- cfg[[k]]
      f <- sicr_be(r, x[[1]], x[[2]], x[[3]], W$growth, ratio = x[[4]])
      data.frame(welt = w, m, i, regel = k, t(fehler(f, b$claims)), K = Kf, n, s = st, That = ev$estimate, Tlow = ev$lower) }))
}
reps <- c(`10` = 160, `20` = 160, `40` = 60)
x <- do.call(rbind, lapply(c(10, 20, 40), function(m) do.call(rbind,
   mclapply(seq_len(reps[[as.character(m)]]), ein, m = m, mc.cores = detectCores()))))
write.csv(x, paste0("analyse/ergebnisse/sim_wahl_", w, ".csv"), row.names = FALSE)
