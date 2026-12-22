# Für Schäden aus Anfalljahren vor 1989 ist das Jahr des Großwerdens nicht beobachtet, prepare_data() setzt es auf
# expected_year_of_growing_large (Vignette: 3). Wie stark hängen Untergrenze für T und Best Estimate daran?
source("analyse/daten.R")
x <- do.call(rbind, mclapply(c(2, 3, 5, 8), function(jahr) {
   e <- prepare_data(claims_data_xmpl, indices_xmpl, 400000, first, last, jahr, rc_vig, pool_of_annuities_xmpl)
   r <- pool_rows(e, years, exclude = special); cl <- current_claims(e, last, first); cl <- cl[!cl$id %in% special, ]
   be <- function(T) sum(be_per_claim(sicr_be(r, rc_vig, 17, T, growth), cl, level)) / 1e6
   set.seed(1); ev <- end_of_tail_evidence(r, 17, 10000)
   data.frame(jahr, T = ev$estimate, unten95 = ev$lower, be50 = be(50), be60 = be(60)) }, mc.cores = detectCores()))
print(x, digits = 4); write.csv(x, "analyse/ergebnisse/grossjahr.csv", row.names = FALSE)
# Einordnung: beobachtetes Jahr des Großwerdens ab 1989, Anteil der Schäden von vor 1989 an den offenen Poolzeilen im Tail
s <- ecd[ecd$Origin_year >= first & !duplicated(ecd$Claim_id), "Dev_year_of_growing_large"]; print(c(mittel = mean(s), quantile(s, c(.5, .9))))
alt <- rows$id %in% ecd$Claim_id[ecd$Origin_year < first]; o <- rows$R >= 1
print(vapply(c(17, 25, 36), function(d) mean(alt[o & rows$d >= d]), 0)); cat("letztes Jahr ab 1989:", max(rows$d[!alt]), "\n")
