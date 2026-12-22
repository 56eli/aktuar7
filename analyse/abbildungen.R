# Abbildungen des Papers, nach den anderen Skripten starten.
suppressMessages(library(ggplot2)); E <- "analyse/ergebnisse/"
ink <- "#191919"; mut <- "#666666"; blau <- "#257de0"
th <- theme_minimal(base_size = 9) + theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "#e7e7e7", linewidth = .3),
   axis.text = element_text(colour = mut), axis.title = element_text(colour = mut), strip.text = element_text(colour = ink, face = "bold", hjust = 0),
   legend.position = "top", legend.justification = "left", legend.title = element_text(colour = mut), legend.margin = margin(0, 0, 0, 0), panel.spacing = unit(12, "pt"))
sp <- function(n, p, h) ggsave(paste0("paper/abb/", n, ".pdf"), p, width = 6.3, height = h, device = cairo_pdf)
de <- function(x) format(x, decimal.mark = ",", trim = TRUE)
# 1 Klassenzahl, Simulation
x <- read.csv(paste0(E, "sim_klassen.csv")); x <- x[x$regel == "opt5" & !x$fill, ]
nam <- c(ges = "Summe aller Schäden", gross = "Summe der größten 10 %", einzel = "Verteilung auf die Schäden")
l <- do.call(rbind, lapply(names(nam), function(v) data.frame(K = x$K, m = x$m, y = 100 * x[[v]], was = nam[[v]]))); l$was <- factor(l$was, nam)
l$m <- factor(l$m, labels = c("halb", "wie Beispieldaten", "doppelt", "vierfach"))
sp("abb1", ggplot(l, aes(K, y, colour = m)) + geom_line(linewidth = .7) + geom_point(size = 1.3) + facet_wrap(~was) +
   scale_colour_manual("Bestandsgröße", values = c("#84b9f3", "#338ced", "#1757ac", "#0e3d7e")) + scale_y_continuous(limits = c(0, NA)) +
   scale_x_continuous(breaks = c(1, 5, 10, 15, 20)) + labs(x = "Anzahl der Reserveklassen K", y = "Fehler in % des Best Estimates") + th, 2.7)
# 2 Empfindlichkeit, Beispieldaten
k <- read.csv(paste0(E, "bsp_klassen.csv")); k <- k[k$regel == "volumen", ]; s <- read.csv(paste0(E, "bsp_start.csv")); t <- read.csv(paste0(E, "bsp_ende.csv"))
n <- c("Anzahl der Klassen K", "Tailbeginn s", "Tailende T")
d <- rbind(data.frame(x = k$K, k[c("be", "se")], w = n[1]), data.frame(x = s$s, s[c("be", "se")], w = n[2]), data.frame(x = t$T, t[c("be", "se")], w = n[3])); d$w <- factor(d$w, n)
sp("abb2", ggplot(d, aes(x, be)) + geom_ribbon(aes(ymin = be - se, ymax = be + se), fill = "#cce3fd") + geom_line(colour = blau, linewidth = .7) + geom_point(colour = blau, size = 1.3) +
   facet_wrap(~w, scales = "free_x") + scale_y_continuous(limits = c(0, NA)) + labs(x = NULL, y = "Best Estimate in Mio.") + th, 2.5)
# 3 Zahlung je Reserve
q <- read.csv(paste0(E, "quote.csv")); q <- q[q$jahre == "1990-2023", ]
sp("abb3", ggplot(q, aes(d, 100 * quote)) + geom_linerange(aes(ymin = 100 * lo, ymax = 100 * hi), colour = "#84b9f3", linewidth = .8) + geom_point(colour = blau, size = 1.8) +
   annotate("segment", x = 17, xend = 51, y = 3.6, yend = 0, linetype = 2, colour = mut) + annotate("text", x = 47, y = 1.35, label = "linear bis T = 50", hjust = 0, size = 2.8, colour = mut) +
   scale_y_continuous(limits = c(0, NA)) + scale_x_continuous(breaks = seq(0, 50, 10), limits = c(1, 57)) + labs(x = "Entwicklungsjahr seit Großwerden", y = "Zahlung in % der Reserve") + th, 2.5)
# 4 Tailende je Welt
w <- do.call(rbind, lapply(c("linear", "tod", "dauer"), function(w) read.csv(paste0(E, "sim_wahl_", w, ".csv"))))
w$T <- ifelse(w$regel == "klassen", 50, ifelse(grepl("^sicr_T", w$regel), suppressWarnings(as.numeric(sub("sicr_T", "", w$regel))), NA)); w <- w[!is.na(w$T), ]
a <- aggregate(ges ~ welt + T, w, mean); r <- aggregate(ges ~ welt + T, w, function(z) sqrt(mean(z^2)))
v <- rbind(cbind(a, was = "Mittlere Abweichung"), cbind(r, was = "Fehler (RMSE)")); v$was <- factor(v$was, unique(v$was))
v$welt <- factor(v$welt, c("linear", "tod", "dauer"), c("linear bis Jahr 50", "steigende Sterblichkeit", "Dauerzahlung"))
sp("abb4", ggplot(v, aes(T, 100 * ges, colour = welt)) + geom_hline(yintercept = 0, colour = "#c2c2c2", linewidth = .4) + geom_line(linewidth = .7) + geom_point(aes(shape = welt), size = 1.6) + facet_wrap(~was) +
   scale_colour_manual("Wahrheit", values = c("#257de0", "#f47230", "#00b894")) + scale_shape_discrete("Wahrheit") + scale_x_continuous(breaks = seq(40, 100, 10)) +
   labs(x = "Gewähltes Tailende T", y = "in % des wahren Best Estimates") + th, 2.7)
write.csv(do.call(rbind, list(cbind(a, was = "bias"), cbind(r, was = "rmse"))), paste0(E, "tailende_welten.csv"), row.names = FALSE)
print(round(100 * xtabs(ges ~ welt + T, a), 1)); print(round(100 * xtabs(ges ~ welt + T, r), 1))
