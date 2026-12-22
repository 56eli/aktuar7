# Beispieldaten von sicr, Parameter wie in der Vignette. Aufruf aus dem Repo-Verzeichnis, sicr muss installiert sein.
source("R/klassen_tail.R"); suppressMessages(library(sicr)); library(parallel)
first <- 1989; last <- 2023; years <- 2014:2023; growth <- 1.03
rc_vig <- c(1, 200001, 400001, 700001, 1400001)
special <- c("Claim#3258", "Claim#3200", "Claim#3164", "Claim#2691", "Claim#1474")
ecd <- prepare_data(claims_data_xmpl, indices_xmpl, 400000, first, last, 3, rc_vig, pool_of_annuities_xmpl)
rows_alle <- pool_rows(ecd, years)                    # wie in der Vignette: Sonderschäden bleiben in den Pools
rows <- pool_rows(ecd, years, exclude = special)      # unser Standard: auch aus den Pools herausgenommen
claims <- current_claims(ecd, last, first)
claims <- claims[!claims$id %in% special, ]           # wie in der Vignette: Sonderschäden getrennt
level <- indices_xmpl$Transition_factor[indices_xmpl$Calendar_year == last]
