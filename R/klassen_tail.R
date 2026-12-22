# Reserveklassen, Tailbeginn und Tailende für sicr 1.1.1 bestimmen (nur base R).
# Herleitung: paper/klassen_tail.pdf. sicr selbst wird nicht verändert.
#
# Bezeichnungen wie in sicr: reserve_classes = Untergrenzen der Klassen 1..K (die erste ist 1), Klasse 0 = geschlossen,
# start_of_tail = erstes Tailjahr s, end_of_tail = letztes Zahlungsjahr T.


#' Poolzeilen aus extended_claims_data (Ausgabe von prepare_data())
#'
#' @param exclude Claim_ids, die nicht in die Pools sollen (Sonderschäden). sicr nimmt sie nicht von selbst heraus.
#' @returns data.frame: id, cal, d (Entwicklungsjahr), R (Eingangsreserve), Z (Zahlung), X (Reserve am Jahresende), indexiert.
pool_rows <- function(extended_claims_data, years_for_pools, exclude = NULL) {
   e <- extended_claims_data
   e <- e[e$Calendar_year %in% years_for_pools & e$Dev_year_since_large >= 2 & !e$Claim_id %in% exclude, ]
   data.frame(id = e$Claim_id, cal = e$Calendar_year, d = e$Dev_year_since_large, R = e$Ind_entry_cl_reserve,
              Z = e$Ind_cl_payment_cal, X = e$Ind_cl_reserve)
}


#' Bestand am Ende des Jahres `year`: id, d, R (Anfalljahre ab first_orig_year, wie generate_claims_list())
current_claims <- function(extended_claims_data, year, first_orig_year = -Inf) {
   e <- extended_claims_data
   e <- e[e$Calendar_year == year & e$Dev_year_since_large >= 1 & e$Origin_year >= first_orig_year, ]
   data.frame(id = e$Claim_id, d = e$Dev_year_since_large, R = e$Ind_cl_reserve)
}


#' Tailfaktor wie sicr::tail_factor()
tail_f <- function(d, s, eot) pmin(1, pmax(0, 1 - (d - s) / (eot - s + 1)))


#' Exakter Best Estimate je Klasse und Entwicklungsjahr, ohne Simulation
#'
#' Entspricht dem Erwartungswert der Schadenzahlungen (ohne Renten) von sicr, aber im Preisniveau des Indexjahrs (index_year),
#' weil die Poolzeilen indexiert sind. Für Beträge wie von sicr() in [be_per_claim()] `level` angeben.
#' @param rows Ausgabe von [pool_rows()], @param growth 1 + künftige Inflation, @param w Gewicht je Zeile (Bootstrap)
#' @param fill FALSE: leerer Pool = Zahlung 0, Klasse bleibt (wie sicr). TRUE: leerer Pool vor dem Tail bekommt die
#'   Zeilen des nächstgelegenen Jahres der Klasse vor dem Tail; nur wenn es keines gibt, den Tailpool. Ein leerer Tailpool
#'   bleibt leer: Zahlungen aus den ersten Jahren sind viel höher und würden sonst bis zum Tailende weiterlaufen.
#' @param ratio FALSE: Tailzahlungen einzeln durch den Tailfaktor teilen und mitteln (wie sicr). TRUE: Summe der
#'   Zahlungen durch Summe der Tailfaktoren (nur zum Vergleich, siehe Paper Abschnitt 5).
#' @returns Liste: V[Klasse + 1, d] = Best Estimate eines Schadens, der im Jahr d steht; n = Poolgrößen;
#'   pay[Klasse + 1, d] = mittlere Zahlung, trans[[d]] = Übergangsquoten.
sicr_be <- function(rows, reserve_classes, start_of_tail, end_of_tail, growth = 1, w = NULL, fill = FALSE, ratio = FALSE) {
   s <- start_of_tail; eot <- end_of_tail; stopifnot(s == round(s), eot == round(eot)); K <- length(reserve_classes) + 1L
   stopifnot(s >= 3, eot >= s)
   if (is.null(w)) w <- rep(1, nrow(rows))
   use <- rows$d <= eot & w > 0
   d <- rows$d[use]; w <- w[use]
   k <- findInterval(rows$R[use], reserve_classes) + 1L
   j <- findInterval(rows$X[use], reserve_classes) + 1L
   f <- tail_f(d, s, eot); z <- rows$Z[use] / if (ratio) 1 else f
   dd <- pmin(d, s) - 1L                      # Spalten: Jahre 2..s-1, letzte Spalte = Tail
   D <- s - 1L
   cell <- k + (dd - 1L) * K
   sums <- function(x, i, m) {                # Summe von x je Zelle 1..m
      r <- numeric(m); a <- rowsum(x, i, reorder = FALSE); r[as.integer(rownames(a))] <- a; r }
   counts <- if (all(w == 1)) function(i, m) as.numeric(tabulate(i, m)) else function(i, m) sums(w, i, m)
   n <- counts(cell, K * D)
   mu <- sums(w * z, cell, K * D)
   P <- counts(cell + (j - 1L) * K * D, K * D * K); dim(P) <- c(K * D, K)
   if (ratio) { nf <- sums(w * f, cell, K * D); mu <- ifelse(nf > 0, mu / nf * n, 0) }
   count <- n
   for (cc in which(n == 0)) {
      kk <- (cc - 1L) %% K + 1L; col <- (cc - 1L) %/% K + 1L
      from <- NA
      if (fill && col < D) {                  # col == D ist der Tailpool
         full <- which(count[kk + (seq_len(D - 1L) - 1L) * K] > 0)
         if (!length(full) && count[kk + (D - 1L) * K] > 0) full <- D
         if (length(full)) from <- kk + (full[which.min(abs(full - col))] - 1L) * K
      }
      if (is.na(from)) { P[cc, kk] <- 1; n[cc] <- 1 } else { P[cc, ] <- P[from, ]; mu[cc] <- mu[from]; n[cc] <- count[from] }
   }
   mu <- mu / n; P <- P / n
   V <- matrix(0, K, eot); pay <- V; trans <- vector("list", s)
   for (y in seq(eot, 2)) {
      i <- seq_len(K) + (min(y, s) - 2L) * K
      pay[, y] <- mu[i] * tail_f(y, s, eot)
      if (y <= s) trans[[y]] <- P[i, , drop = FALSE]
      V[, y - 1L] <- growth * (pay[, y] + P[i, , drop = FALSE] %*% V[, y])
   }
   list(V = V, pay = pay, trans = trans, n = matrix(count, K), reserve_classes = reserve_classes, end_of_tail = eot)
}


#' Best Estimate je Schaden des Bestands
#'
#' @param level Preisniveau des letzten Kalenderjahrs gegenüber dem Indexjahr: indices$Transition_factor in der Zeile
#'   Calendar_year == last_orig_year. Nur damit sind es die Beträge von sicr(). Mit 1 bleibt es beim Preisniveau des Indexjahrs.
be_per_claim <- function(fit, claims, level = 1) {
   v <- numeric(nrow(claims)); ok <- claims$d < fit$end_of_tail
   v[ok] <- fit$V[cbind(findInterval(claims$R[ok], fit$reserve_classes) + 1L, claims$d[ok])]
   v * level
}


#' Klassen mit gleichem Reservevolumen der offenen Schäden (Praxis laut DAV-Bericht 2025)
classes_volume <- function(reserves, K) {
   r <- sort(reserves[reserves >= 1]); stopifnot("keine offenen Reserven" = length(r) > 0); v <- cumsum(r) / sum(r)
   unique(c(1, vapply(seq_len(K - 1) / K, function(q) r[which(v > q)[1]], 0)))
}


#' Klassen mit gleich vielen offenen Schäden
classes_count <- function(reserves, K) {
   r <- reserves[reserves >= 1]; stopifnot("keine offenen Reserven" = length(r) > 0)
   unique(c(1, unname(quantile(r, seq_len(K - 1) / K, type = 1))))
}


#' Klassen mit kleinster Streuung bei gegebener Anzahl K (Satz 2), durch dynamische Programmierung (Fisher 1958)
#'
#' Minimiert sum(w * (R - m_k)^2) mit w = R^(-2 * lambda) und dem gewichteten Klassenmittel m_k.
#' Ein Pool von sicr verwendet das ungewichtete Mittel, für lambda > 0 ist das Kriterium deshalb eine Näherung (Paper 3.2).
#' @param lambda 0: absoluter Fehler (große Schäden bestimmen alles), 0.5: dazwischen, 1: relativer Fehler.
#' @param min_n kleinste Zahl von Poolzeilen je Klasse, @param grid Zahl der Stützstellen
#' @param plain_mean TRUE: Streuung um das ungewichtete Klassenmittel, wie es ein Pool verwendet (zum Vergleich, analyse/kriterium.R)
#' @returns Untergrenzen der Klassen, erste = 1; mit Warnung weniger als K Klassen, wenn min_n mehr nicht zulässt. Attribut loss = Verlust für 1..K Klassen, alle = Grenzen für 1..K.
classes_optimal <- function(reserves, K, lambda = 0.5, min_n = 20, grid = 300, plain_mean = FALSE) {
   r <- sort(reserves[reserves >= 1]); N <- length(r)
   stopifnot("keine offenen Reserven" = N > 0, "K muss eine ganze Zahl ab 1 sein" = K >= 1 && K == round(K))
   # Raster gleichabständig in log(R), jede Zelle ein Block
   br <- unique(findInterval(exp(seq(log(r[1]), log(r[N]), length.out = grid + 1)), r))
   ends <- unique(c(br[br >= 1 & br < N], N)); G <- length(ends)
   w <- r^(-2 * lambda)
   S <- function(x) c(0, cumsum(x)[ends]); s0 <- S(w); s1 <- S(w * r); s2 <- S(w * r^2); sr <- S(r); nn <- c(0, ends)
   cost <- function(a, b) {                   # Blöcke a..b
      A0 <- s0[b + 1] - s0[a]; A1 <- s1[b + 1] - s1[a]
      m <- if (plain_mean) (sr[b + 1] - sr[a]) / (nn[b + 1] - nn[a]) else A1 / A0
      v <- s2[b + 1] - s2[a] - 2 * m * A1 + m^2 * A0
      ifelse(nn[b + 1] - nn[a] < min_n, Inf, pmax(v, 0))
   }
   L <- matrix(Inf, K, G); from <- matrix(NA_integer_, K, G)
   L[1, ] <- cost(rep(1L, G), seq_len(G))
   for (k in seq_len(K)[-1]) for (b in seq(k, length.out = max(0, G - k + 1))) {
      a <- k:b; v <- L[k - 1, a - 1] + cost(a, rep(b, length(a)))
      i <- which.min(v); L[k, b] <- v[i]; if (is.finite(v[i])) from[k, b] <- a[i]
   }
   path <- function(k) { out <- numeric(0); b <- G
      while (k > 1) { a <- from[k, b]; if (is.na(a)) return(NULL)
         out <- c(mean(r[ends[a - 1] + 0:1]), out); b <- a - 1L; k <- k - 1 }
      c(1, out) }
   alle <- lapply(seq_len(K), path)
   res <- alle[[max(which(!vapply(alle, is.null, NA)))]]
   if (length(res) < K) warning("nur ", length(res), " statt ", K, " Klassen möglich (min_n = ", min_n, ")")
   attr(res, "loss") <- L[, G]; attr(res, "alle") <- alle
   res
}


#' Faustformel für die Zahl der Klassen (Satz 3)
#'
#' @param n Schäden im Pool je Entwicklungsjahr, @param spread Verhältnis größte / kleinste relevante Reserve,
#' @param cv Variationskoeffizient der künftigen Gesamtzahlung bei gegebener Reserve
number_of_classes <- function(n, spread, cv = 1) (log(spread)^2 * n / (6 * cv^2))^(1 / 3)


#' Verschiedene Schäden der obersten Klasse im Tail. Unter etwa 5: eine Klasse weniger nehmen (Paper Abschnitt 6).
top_class_claims <- function(rows, reserve_classes, start_of_tail, end_of_tail)
   length(unique(rows$id[rows$R >= max(reserve_classes) & rows$d >= start_of_tail & rows$d <= end_of_tail]))


#' Bootstrap-Gewichte über ganze Schäden
claim_weights <- function(rows) {
   ids <- unique(rows$id)
   tabulate(sample.int(length(ids), replace = TRUE), length(ids))[match(rows$id, ids)]
}


#' Lohnt sich im Jahr d noch ein eigener Pool? (Satz 4)
#'
#' Vergleicht in jeder Klasse die mittlere Zahlung des Jahres d mit der aller Jahre ab d + 1 (Tailniveau). Die Abweichungen der
#' Klassen werden quadratisch zusammengefasst, gewichtet mit dem Reservevolumen, damit sie sich nicht gegenseitig aufheben.
#' Die Schwelle ist sqrt(2) * cv * sqrt(1 / n + 1 / n_später): Satz 4 gilt für die wahre Abweichung, die beobachtete enthält
#' zusätzlich Zufall (Herleitung im Paper, Abschnitt 4).
#' Die Prüfung trennt schwach: Bei Beständen wie den Beispieldaten besteht auch ein Jahr, in dem die Zahlung je Reserve noch
#' deutlich höher ist, in etwa der Hälfte der Fälle. TRUE heißt nur "kein Widerspruch", nicht "geeignet" (analyse/tailpruefung.R).
#' @returns data.frame je Jahr: rows = Zeilen (offene Klassen); pooled = Zahlung je Reserve im Jahr gegen Jahre ab d + 1 minus 1,
#'   über alle Klassen, nur zur Information; deviation und tolerance = relative Abweichung und Schwelle über die prüfbaren Klassen;
#'   unchecked = Nummern der Klassen, die nicht prüfbar sind: ab diesem Jahr ohne Zeilen (der Tailpool wäre leer, sicr zahlt dann
#'   nichts) oder ohne Zeilen bzw. Zahlungen in den Jahren danach (kein Vergleich möglich);
#'   tail_ok = FALSE, wenn deviation >= tolerance in diesem Jahr oder in der Summe der Quadrate ab diesem Jahr. Einzelne spätere
#'   Jahre dürfen darüber liegen, das kommt durch Zufall vor. Sonst NA (mit Warnung), wenn eine Klasse oder das ganze Jahr nicht
#'   prüfbar ist, und TRUE nur, wenn alle Klassen geprüft sind. Nicht prüfbare Jahre und Klassen zählen für die früheren Jahre nicht mit.
start_of_tail_table <- function(rows, reserve_classes, end_of_tail, years = 4:20) {
   r <- rows[rows$R >= 1 & rows$d <= end_of_tail, ]; r$k <- findInterval(r$R, reserve_classes)
   out <- do.call(rbind, lapply(sort(years), function(y) {
      l <- r[r$d >= y, ]; l$f <- l$Z / tail_f(l$d, y, end_of_tail); now <- l$d == y
      if (!any(now) || all(now)) return(data.frame(d = y, rows = sum(now), pooled = NA, deviation = NA, tolerance = NA, unchecked = "alle"))
      g <- vapply(seq_along(reserve_classes), function(k) { x <- l[l$k == k, ]; i <- x$d == y
         if (nrow(x) && !any(i)) return(c(vol = 0, delta = 0, se = 0))           # eigener Pool leer, Tailpool nicht: nichts zu vergleichen
         a <- mean(x$f[i]); b <- mean(x$f[!i])                                   # NaN, wenn es keine Zeilen gibt
         if (isTRUE(a == 0 && b == 0)) return(c(vol = sum(x$R[i]), delta = 0, se = 0))
         if (is.na(b) || b <= 0) return(c(vol = NA, delta = NA, se = NA))
         c(vol = sum(x$R[i]), delta = a / b - 1, se = sd(x$f) / mean(x$f) * sqrt(1 / sum(i) + 1 / sum(!i))) }, numeric(3))
      bad <- colSums(!is.finite(g)) > 0
      g <- g[, !bad, drop = FALSE]; total <- function(x) sqrt(sum((g["vol", ] * x)^2)) / sum(g["vol", ])
      data.frame(d = y, rows = sum(now), pooled = sum(l$Z[now]) / sum(l$R[now]) / (sum(l$f[!now]) / sum(l$R[!now])) - 1,
                 deviation = total(g["delta", ]), tolerance = sqrt(2) * total(g["se", ]), unchecked = paste(which(bad), collapse = ", "))
   }))
   none <- is.na(out$deviation); part <- !none & out$unchecked != ""
   if (any(none)) warning("nicht prüfbar, zu wenige Zeilen: Jahr ", paste(out$d[none], collapse = ", "))
   if (any(part)) warning("nicht alle Klassen prüfbar (Tailpool leer oder später keine Zahlungen): ",
      paste0("Klasse ", unique(out$unchecked[part]), " im Jahr ", vapply(unique(out$unchecked[part]), function(u)
         paste(out$d[part & out$unchecked == u], collapse = ", "), ""), collapse = "; "))
   excess <- ifelse(none, 0, out$deviation^2 - out$tolerance^2)
   ok <- out$deviation < out$tolerance & rev(cumsum(rev(excess))) < 0
   out$tail_ok <- ifelse(none | (ok & part), NA, ok)
   out
}


#' Wert einer Tailzahlung von 1 bis zum Tailende, wenn die Restreserve je Jahr auf kappa sinkt (Satz 5)
tail_value <- function(end_of_tail, s, kappa) vapply(end_of_tail, function(T) sum(tail_f(s:T, s, T) * kappa^(0:(T - s))), 0)


#' Was sagen die Daten über das Tailende? (Abschnitt 5)
#'
#' Gerade durch Zahlung / Reserve ab Jahr s, Nullstelle = T + 1. Bootstrap über Schäden.
#' Ziehungen ohne brauchbare Gerade (alle Zeilen in einem Jahr) zählen nicht mit; bei mehr als 5 % davon kommt eine Warnung.
#' @returns estimate (Inf, wenn die Quote nicht fällt) und lower = untere Grenze (einseitig, `level`).
#'   Die Grenze gilt nur näherungsweise: bei level = 0.95 hielt sie in der Simulation in 92 bis 95 % der Bestände (analyse/abdeckung.R).
end_of_tail_evidence <- function(rows, s, B = 5000, level = 0.95) {
   r <- rows[rows$R >= 1 & rows$d >= s, ]; x <- r$d - s
   if (length(unique(x)) < 2) stop("ab Jahr ", s, " gibt es offene Schäden in weniger als zwei Entwicklungsjahren")
   ids <- unique(r$id); i <- match(r$id, ids); n <- length(ids)
   M <- rowsum(cbind(r$R, r$R * x, r$R * x^2, r$Z, r$Z * x), i, reorder = FALSE)   # Regression von Z/R auf x, Gewicht R
   T <- function(w) { m <- colSums(w * M); den <- m[1] * m[3] - m[2]^2
      if (den <= 1e-9 * m[1] * m[3]) return(NA_real_)
      b <- (m[1] * m[5] - m[2] * m[4]) / den; a <- (m[4] - b * m[2]) / m[1]
      if (a <= 0) NA else if (b >= 0) Inf else s - 1 - a / b }
   bs <- replicate(B, T(tabulate(sample.int(n, replace = TRUE), n)))
   if (mean(is.na(bs)) > .05) warning("zu wenige Schäden ab Jahr ", s, ": ", round(100 * mean(is.na(bs))), " % der Ziehungen unbrauchbar")
   list(estimate = unname(T(rep(1, n))), lower = unname(quantile(bs, 1 - level, na.rm = TRUE, type = 1)))
}
