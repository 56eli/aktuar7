# Künstliche Bestände mit bekannter Wahrheit. Größenordnungen aus den Beispieldaten von sicr (z. B. analyse/ergebnisse/quote.csv).
# Die Zahlung eines Jahres und die neue Reserve sind im Mittel proportional zur Reserve. Der wahre Best Estimate eines
# Schadens mit Reserve R im Jahr d ist deshalb R * a_d mit a_d = growth * (pay_d + keep_d * a_{d+1}).
#
# Drei Welten, sie unterscheiden sich nur ab Jahr 17:
#   linear   Zahlung je Reserve fällt linear bis 0 nach Jahr 50: die Annahme von sicr stimmt genau (s = 17, T = 50)
#   tod      Zahlung je Reserve bleibt gleich, Schäden enden mit steigender Sterblichkeit (Gompertz)
#   dauer    Zahlung je Reserve bleibt gleich, keine zusätzliche Sterblichkeit, Schluss nach Jahr 80
DMAX <- 80
welt <- function(name, growth = 1.03) {
   d <- 1:(DMAX + 1)
   pay <- c(0, .11, .10, .07, .07, .06, .06, .055, .055, .041, .041, .041, rep(.036, DMAX - 11))
   keep <- ifelse(d <= 12, .92, .945); close <- rep(.025, length(d)); zero <- pmin(.75, .05 * d)
   if (name == "linear") pay <- pay * tail_f(d, 17, 50)
   if (name == "tod") {
      tod <- pmin(1, ifelse(d >= 17, .012 * exp(.10 * (d - 17)), 0))
      keep <- keep * (1 - tod); close <- 1 - (1 - close) * (1 - tod)
   }
   pay[DMAX + 1] <- 0; keep[DMAX + 1] <- 0; close[DMAX + 1] <- 1
   a <- numeric(DMAX + 1)
   for (y in DMAX:1) a[y] <- growth * (pay[y + 1] + keep[y + 1] * a[y + 1])
   list(name = name, pay = pay, keep = keep, close = close, zero = zero, a = a, growth = growth)
}

# m neue Großschäden je Jahr, 54 Anfalljahre, Pool = letzte `years` Kalenderjahre
bestand <- function(W, m, years = 10, cohorts = 54) {
   n <- m * cohorts; age <- rep(seq_len(cohorts), each = m)     # Alter = Entwicklungsjahr am Stichtag
   R <- rlnorm(n, log(4.7e5), .75); out <- vector("list", cohorts)
   act <- seq_len(n)
   for (y in seq_len(cohorts)[-1]) {
      act <- which(age >= y)
      r <- R[act]; k <- length(act)
      z <- r * W$pay[y] * (runif(k) >= W$zero[y]) / (1 - W$zero[y]) * rgamma(k, .5, .5)
      # meist kleine Änderung, selten ein Sprung, eher nach unten; im Mittel genau keep
      jump <- runif(k) < .12; lr <- ifelse(jump, rnorm(k, -.5, .6), rnorm(k, 0, .05))
      cl <- W$close[y]
      nr <- (runif(k) >= cl) * r * W$keep[y] / max(1 - cl, 1e-9) * exp(lr) / (.12 * exp(-.5 + .18) + .88 * exp(.00125))
      nr[nr < 1] <- 0
      in_pool <- age[act] - y < years
      out[[y]] <- data.frame(id = act, cal = -(age[act] - y), d = y, R = r, Z = z, X = nr)[in_pool, ]
      R[act] <- nr
   }
   cl <- data.frame(id = seq_len(n), d = age, R = R); cl <- cl[cl$R > 0, ]
   cl$v <- cl$R * W$a[cl$d]
   list(rows = do.call(rbind, out), claims = cl)
}

# Fehlermaße: ges = Bestand, einzel = Summe der absoluten Fehler je Schaden / Best Estimate, gross = Summe der größten 10 % der Schäden
fehler <- function(fit, cl) {
   v <- be_per_claim(fit, cl); top <- cl$R >= quantile(cl$R, .9)
   c(ges = sum(v) / sum(cl$v) - 1, einzel = sum(abs(v - cl$v)) / sum(cl$v),
     gross = sum(v[top]) / sum(cl$v[top]) - 1)
}
rmse <- function(x) sqrt(mean(x^2))
