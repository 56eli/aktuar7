# aktuar7: Reserveklassen, Tailbeginn und Tailende in sicr

Drei Fragen zu [sicr](https://github.com/dskowasch/sicr) 1.1.1, theoretisch hergeleitet und nachgerechnet:
Wie wählt man Anzahl und Einteilung der Reserveklassen, den Übergang zum Tail und das Ende des Tails optimal?

**Zum Lesen: [paper/klassen_tail.pdf](paper/klassen_tail.pdf)** (Antworten auf Seite 1)

## Ergebnis in Kürze

| Frage | Antwort | Wirkung |
|---|---|---|
| Anzahl der Klassen | Faustformel `number_of_classes()`; Beispieldaten: 8 bis 9 statt 5. 6 bis 14 sind praktisch gleich gut | Summe kaum, große Schäden stark |
| Einteilung | Grenze in der Mitte zwischen den mittleren Reserven der Nachbarklassen: `classes_optimal()` | klein gegenüber „gleiches Reservevolumen“ |
| Tailbeginn | sobald die Zahlung je Reserve nicht mehr deutlich fällt, etwa Jahr 8 bis 13, spätestens 17 | klein |
| Tailende | **aus den Daten nicht optimal bestimmbar**, nur eine Untergrenze. Fachlich begründen; 50 bis 60 ist vertretbar | am größten: T = 60 statt 50 gibt +6 %, T = 70 +15 % |

Nicht untersucht: Rückversicherung, Renten und Spätschäden. Geprüft an einem einzigen Datensatz und an künstlichen Beständen, die ihm nachgebildet sind.

## Benutzen

```r
library(sicr)
source("R/klassen_tail.R")                               # nur base R
rows <- pool_rows(extended_claims_data, 2014:2023)       # Ausgabe von prepare_data(), ohne Sonderschäden
offen <- rows[rows$R >= 1, ]
q <- quantile(offen$R, c(.05, .95))
K <- round(number_of_classes(n = sum(offen$d <= 16) / 15, spread = q[2] / q[1]))
reserve_classes <- as.numeric(classes_optimal(offen$R, K))
start_of_tail_table(rows, reserve_classes, end_of_tail = 60)  # Tail möglich, sobald |deviation| < tolerance
end_of_tail_evidence(rows, s = 17)                            # Schätzwert und Untergrenze für T
```

Mit neuen Klassen `prepare_data()` und `generate_pools()` erneut aufrufen. `sicr_be()` rechnet den Best Estimate der Schadenzahlungen
exakt in Millisekunden, praktisch für Sensitivitäten.

## Nachrechnen

Aus dem Repo-Verzeichnis, Ergebnisse in `analyse/ergebnisse/`.

| Skript | Inhalt | Dauer (4 Kerne) |
|---|---|---|
| `tests/test_klassen_tail.R` | Formeln, Abgleich mit sicr 1.1.1 oder aktuar3 | Sekunden |
| `analyse/beispiel.R`, `tailende.R`, `empfehlung.R`, `rueckvergleich.R` | Beispieldaten (braucht sicr) | je unter 30 s |
| `analyse/sim_klassen.R` | Simulation Klassen | 2 min |
| `analyse/sim_tail.R` | Simulation Tail, Raster über s und T | 1 min |
| `analyse/sim_wahl.R linear`, `tod`, `dauer` | Auswahlregeln im Vergleich, ein Aufruf je Welt | je 30 s |
| `analyse/abbildungen.R` | Abbildungen (ggplot2), zuletzt | Sekunden |

## Quellen

[sicr](https://github.com/dskowasch/sicr) (Methode, Beispieldaten), [aktuar3](https://github.com/56eli/aktuar3) (exakte Erwartungswerte zum Abgleich),
[aktuar6](https://github.com/56eli/aktuar6) (Sonderschäden),
[DAV-Ergebnisbericht 2025](https://aktuar.de/content/PDF/Fachwissen/2025-02-04_DAV_SV_EB_Stochastische_Einzelschadenreservierung.pdf) (heutige Praxis).
Text und Code stammen von Claude (KI); eine fachliche Prüfung durch einen Aktuar steht aus.
