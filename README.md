# aktuar7: Reserveklassen, Tailbeginn und Tailende in sicr

Drei Fragen zu [sicr](https://github.com/dskowasch/sicr) 1.1.1, theoretisch hergeleitet und nachgerechnet:
Wie wählt man Anzahl und Einteilung der Reserveklassen, den Übergang zum Tail und das Ende des Tails optimal?

**Zum Lesen: [paper/klassen_tail.pdf](paper/klassen_tail.pdf)** (Antworten auf Seite 1)

## Ergebnis in Kürze

| Frage | Antwort | Wirkung |
|---|---|---|
| Anzahl der Klassen | Faustformel `number_of_classes()`, dann weniger, bis die oberste Klasse im Tail mindestens 5 Schäden hat; Beispieldaten: 7 (Vignette: 5) | gegenüber 5 Klassen gering; mit 1 bis 3 Klassen werden große Schäden stark unterschätzt |
| Einteilung | Grenze in der Mitte zwischen den mittleren Reserven der Nachbarklassen: `classes_optimal()` (gute Näherung, kein strenges Optimum) | klein gegenüber „gleiches Reservevolumen“ |
| Tailbeginn | sobald die Zahlung je Reserve nicht mehr deutlich fällt, etwa Jahr 8 bis 13, spätestens 17 | mittel: s = 13 statt 17 gibt −3,3 %, s = 10 −4,7 % |
| Tailende | **aus den Daten nicht optimal bestimmbar**, nur eine ungefähre Untergrenze (rund 52), und die hängt am angenommenen Jahr des Großwerdens der Schäden vor 1989 (3. Jahr; beim 5. rund 49). Fachlich begründen; 50 bis 60 ist vertretbar | groß: T = 60 statt 50 gibt +6 %, T = 70 +15 % |
| Sonderschäden | Abwägung, ob man sie auch aus den **Pools** nimmt (die Vignette lässt sie drin): ohne sie ist die Summe meist etwas genauer, aber die größten übrigen Schäden werden stärker unterschätzt (Simulation: 10 bis 15 %, bei Dauerzahlungen rund 30 %). Wirkung immer ausweisen; hier ist ohne gerechnet | groß: 82,2 statt 87,9 Mio. |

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
start_of_tail_table(rows, reserve_classes, end_of_tail = 60)  # grobe Kontrolle, siehe unten; NA: Klasse nicht prüfbar
end_of_tail_evidence(rows, s = 17)                            # Schätzwert und ungefähre Untergrenze für T
# Best Estimate je Schaden. level rechnet vom Indexjahr auf das letzte Kalenderjahr um, sonst passt es nicht zu sicr()
bestand <- current_claims(extended_claims_data, 2023, first_orig_year = 1989)
bestand <- bestand[!bestand$id %in% special_claim_ids, ]
level <- indices$Transition_factor[indices$Calendar_year == 2023]
be <- be_per_claim(sicr_be(rows, reserve_classes, 13, 60, growth = 1.03), bestand, level)
```

`start_of_tail_table()` trennt nur schwach: In künstlichen Beständen dieser Größe besteht ein Jahr, in dem die Zahlung je Reserve noch 21 bis 37 % zu hoch ist, in 50 bis 58 % der Fälle, ein Jahr mit höchstens 10 % Abweichung
in 59 bis 64 %. `tail_ok = TRUE` heißt also nur „kein Widerspruch“. Den Tailbeginn aus dem Verlauf der Zahlung je Reserve ablesen (Paper, Abschnitt 4).

Mit neuen Klassen `prepare_data()` und `generate_pools()` erneut aufrufen, für die Pools mit oder ohne die Zeilen der Sonderschäden, passend zu `exclude`. `sicr_be()` rechnet den Best Estimate der Schadenzahlungen
exakt in Millisekunden, praktisch für Sensitivitäten.

## Nachrechnen

Aus dem Repo-Verzeichnis, Ergebnisse in `analyse/ergebnisse/`.

| Skript | Inhalt | Dauer (4 Kerne) |
|---|---|---|
| `tests/test_klassen_tail.R` | Formeln, Abgleich mit sicr 1.1.1 oder aktuar3 (wird ohne sicr übersprungen, mit Meldung) | Sekunden |
| `analyse/beispiel.R`, `tailende.R`, `empfehlung.R`, `rueckvergleich.R` | Beispieldaten (braucht sicr) | je unter 30 s |
| `analyse/grossjahr.R` | Annahme zum Jahr des Großwerdens der Schäden vor 1989 (braucht sicr) | Sekunden |
| `analyse/abdeckung.R`, `kriterium.R` | Trefferquote der Untergrenze für T, Näherung bei den Klassengrenzen | je 30 s |
| `analyse/sonderschaeden.R`, `tailpruefung.R` | Sonderschäden in den Pools oder nicht, wie gut `start_of_tail_table()` trennt | je 1 min |
| `analyse/sim_klassen.R` | Simulation Klassen | 2 min |
| `analyse/sim_tail.R` | Simulation Tail, Raster über s und T | 1 min |
| `analyse/sim_wahl.R linear`, `tod`, `dauer` | Auswahlregeln im Vergleich, ein Aufruf je Welt | je 30 s |
| `analyse/abbildungen.R` | Abbildungen (ggplot2), zuletzt | Sekunden |

## Quellen

[sicr](https://github.com/dskowasch/sicr) (Methode, Beispieldaten), [aktuar3](https://github.com/56eli/aktuar3) (exakte Erwartungswerte zum Abgleich),
[aktuar6](https://github.com/56eli/aktuar6) (Sonderschäden),
[DAV-Ergebnisbericht 2025](https://aktuar.de/content/PDF/Fachwissen/2025-02-04_DAV_SV_EB_Stochastische_Einzelschadenreservierung.pdf) (heutige Praxis).
Text und Code stammen von Claude (KI); eine fachliche Prüfung durch einen Aktuar steht aus.
