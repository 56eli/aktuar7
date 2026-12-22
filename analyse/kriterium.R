# Satz 2 rechnet mit dem gewichteten Klassenmittel, ein Pool von sicr mit dem ungewichteten. Was macht das aus? (lambda = 0.5)
source("R/klassen_tail.R"); source("analyse/welt.R"); library(parallel); W <- welt("linear")
D <- function(r, b) { m <- ave(r, findInterval(r, b)); sum((r - m)^2 / r) }      # Kriterium mit ungewichtetem Mittel
x <- do.call(rbind, mclapply(1:150, function(i) { set.seed(20000 + i); b <- bestand(W, 20); r <- b$rows$R; r <- r[r >= 1]
   do.call(rbind, lapply(c(3, 4, 6, 9), function(K) { g <- classes_optimal(r, K); u <- classes_optimal(r, K, plain_mean = TRUE)
      f <- function(cl) fehler(sicr_be(b$rows, cl, 17, 50, W$growth), b$claims)["einzel"]
      data.frame(K, kriterium = D(r, g) / D(r, u) - 1, gewichtet = f(g), ungewichtet = f(u)) })) }, mc.cores = detectCores()))
a <- aggregate(. ~ K, x, mean); a$kriterium_median <- aggregate(kriterium ~ K, x, median)[, 2]; a$se_diff <- aggregate(I(gewichtet - ungewichtet) ~ K, x, function(z) sd(z) / sqrt(length(z)))[, 2]
print(a, digits = 3); write.csv(a, "analyse/ergebnisse/kriterium.csv", row.names = FALSE)
