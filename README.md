# aktuar6: Wann ist ein Schaden ein Sonderschaden?

Theoretische Ergänzung zu [sicr](https://github.com/dskowasch/sicr) 1.1.1: Wie findet man Sonderschäden sinnvoll, statt sie im
Plot auszusuchen?

**Zum Lesen: [paper/sonderschaeden.pdf](paper/sonderschaeden.pdf)** (11 Seiten, Empfehlung auf Seite 1)

## Ergebnis in Kürze

- Ein Schaden ist Sonderschaden, sobald der Pool ihn schlechter schätzt als eine Einzeleinschätzung. Hat diese einen relativen Fehler
  `rho`, liegt die Grenze bei **mittlere Poolreserve / (1 − rho)**, bei `rho` = 30 % also beim 1,43-Fachen.
- Auf den Beispieldaten findet die Regel alle fünf Sonderschäden der Vignette und einen Grenzfall.
- Nimmt man große Schäden nur aus dem Bestand, zählen sie im Pool weiter mit. Dafür gibt es eine zweite Grenze (`fixpoint_limit()`, in den
  Beispieldaten sieben Schäden). Sie braucht mehr große Schäden, als die Beispieldaten enthalten; wie groß der Effekt dort ist, bleibt offen.
- `Reserve2BE_percentage` bewegt den Best Estimate stärker als die genaue Lage der Grenze.

`rho` ist eine Annahme. 0,3 ist ein begründeter Startwert, keine Messung.

## Benutzen

```r
library(sicr)                      # 1.1.1 oder aktuar3
source("R/sonderschaeden.R")       # nur base R

kandidaten <- find_special_claims(extended_claims_data, first_orig_year = 1989, last_orig_year = 2023,
                                  years_for_pools = 2014:2023, start_of_tail = 17, end_of_tail = 50,
                                  rho = 0.3, inflation = 0.03)
kandidaten[kandidaten$Reason != "", ]
```

`Reason` ist `size` (Reserve über der Grenze) oder `thin pool` (zu wenige Vergleichsschäden, einzeln prüfen). `fixpoint_limit()` gibt die
Grenze, die man als zusätzliche oberste Reserveklasse einträgt, `fill_thin_pools()` füllt deren leere Pools behelfsweise; `implied_tolerance()` hilft bei der Wahl von `rho`.

## Nachrechnen

Alle Skripte aus dem Repo-Verzeichnis starten, zusammen etwa eine Minute. Ergebnisse liegen in `analyse/ergebnisse/`.

| Skript | Inhalt | braucht |
|---|---|---|
| `tests/test_sonderschaeden.R` | Tests der Formeln | base R, mit sicr auch die Beispieldaten |
| `analyse/simulation.R` | Vergleich der Verfahren bei bekannter Wahrheit | base R |
| `analyse/beispiel.R` | Kandidaten, Empfindlichkeit, Rückvergleich | sicr |
| `analyse/varianten.R` | Wirkung auf den Best Estimate | [aktuar3](https://github.com/56eli/aktuar3) (`exact = TRUE`) |
| `analyse/abbildungen.R` | Abbildungen des Papers, nach den anderen Skripten | sicr, ggplot2 |

## Früherer Inhalt

Dieses Repo enthielt das Offline-Zip aus [aktuar5](https://github.com/56eli/aktuar5), letzter Stand Commit
[`90ab133`](https://github.com/56eli/aktuar6/tree/90ab133). Das aktuelle Zip kommt aus aktuar4:
[sicrcpp-offline.zip](https://56eli.github.io/aktuar4/offline/sicrcpp-offline.zip). Übersicht aller aktuar-Repos:
[Projektkarte](https://github.com/56eli/aktuar4/blob/main/doku/PROJEKTKARTE.md).
