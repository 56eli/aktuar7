# aktuar7: Reserveklassen, Tailbeginn und Tailende in sicr

Drei Fragen zu [sicr](https://github.com/dskowasch/sicr) 1.1.1, theoretisch hergeleitet und nachgerechnet:
Wie wählt man Anzahl und Einteilung der Reserveklassen, den Übergang zum Tail und das Ende des Tails optimal?

**Zum Lesen: [paper/klassen_tail.pdf](paper/klassen_tail.pdf)** (Antworten auf Seite 1)

## Ergebnis in Kürze

| Frage | Antwort | Wirkung |
|---|---|---|
| Anzahl der Klassen | Faustformel `number_of_classes()`, dann weniger, bis die oberste Klasse im Tail mindestens 5 Schäden hat; Beispieldaten: 7 (Vignette: 5) | gegenüber 5 Klassen gering; mit 1 bis 3 Klassen werden große Schäden stark unterschätzt |
| Einteilung | Grenze in der Mitte zwischen den mittleren Reserven der Nachbarklassen: `classes_optimal()` (gute Näherung, kein strenges Optimum) | klein gegenüber „gleiches Reservevolumen“ |
| Tailbeginn | sobald die Zahlung je Reserve nicht mehr deutlich fällt, etwa Jahr 8 bis 13, spätestens 17 | klein |
| Tailende | **aus den Daten nicht optimal bestimmbar**, nur eine ungefähre Untergrenze. Fachlich begründen; 50 bis 60 ist vertretbar | groß: T = 60 statt 50 gibt +6 %, T = 70 +15 % |
| Sonderschäden | auch aus den **Pools** herausnehmen, nicht nur aus dem Bestand (die Vignette lässt sie drin) | groß: 82,2 statt 87,9 Mio. |

Nicht untersucht: Rückversicherung, Renten und Spätschäden. Geprüft an einem einzigen Datensatz und an künstlichen Beständen, die ihm nachgebildet sind.

## Benutzen

```r
library(sicr)
source("R/klassen_tail.R")                               # nur base R
# extended_claims_data: Ausgabe von prepare_data(); special_claim_ids: Claim_ids der Sonderschäden
rows <- pool_rows(extended_claims_data, 2014:2023, exclude = special_claim_ids)
offen <- rows[rows$R >= 1, ]
q <- quantile(offen$R, c(.05, .95))
K <- round(number_of_classes(n = sum(offen$d <= 16) / 15, spread = q[2] / q[1]))
reserve_classes <- as.numeric(classes_optimal(offen$R, K))
top_class_claims(rows, reserve_classes, 13, 60)               # unter 5: K um 1 senken und neu rechnen
start_of_tail_table(rows, reserve_classes, end_of_tail = 60)  # Tail möglich ab dem ersten Jahr mit tail_ok
end_of_tail_evidence(rows, s = 17)                            # Schätzwert und ungefähre Untergrenze für T
```

Mit neuen Klassen `prepare_data()` und `generate_pools()` erneut aufrufen, für die Pools ohne die Zeilen der Sonderschäden. `sicr_be()` rechnet den Best Estimate der Schadenzahlungen
exakt in Millisekunden, praktisch für Sensitivitäten.

## Nachrechnen

Aus dem Repo-Verzeichnis, Ergebnisse in `analyse/ergebnisse/`.

| Skript | Inhalt | Dauer (4 Kerne) |
|---|---|---|
| `tests/test_klassen_tail.R` | Formeln, Abgleich mit sicr 1.1.1 oder aktuar3 (wird ohne sicr übersprungen, mit Meldung) | Sekunden |
| `analyse/beispiel.R`, `tailende.R`, `empfehlung.R`, `rueckvergleich.R` | Beispieldaten (braucht sicr) | je unter 30 s |
| `analyse/abdeckung.R`, `kriterium.R` | Trefferquote der Untergrenze für T, Näherung bei den Klassengrenzen | je 30 s |
| `analyse/sim_klassen.R` | Simulation Klassen | 2 min |
| `analyse/sim_tail.R` | Simulation Tail, Raster über s und T | 1 min |
| `analyse/sim_wahl.R linear`, `tod`, `dauer` | Auswahlregeln im Vergleich, ein Aufruf je Welt | je 30 s |
| `analyse/abbildungen.R` | Abbildungen (ggplot2), zuletzt | Sekunden |

## Quellen

[sicr](https://github.com/dskowasch/sicr) (Methode, Beispieldaten), [aktuar3](https://github.com/56eli/aktuar3) (exakte Erwartungswerte zum Abgleich),
[aktuar6](https://github.com/56eli/aktuar6) (Sonderschäden),
[DAV-Ergebnisbericht 2025](https://aktuar.de/content/PDF/Fachwissen/2025-02-04_DAV_SV_EB_Stochastische_Einzelschadenreservierung.pdf) (heutige Praxis).
Text und Code stammen von Claude (KI); eine fachliche Prüfung durch einen Aktuar steht aus.
