# aktuar6: Wann ist ein Schaden ein Sonderschaden?

Theoretische Ergänzung zu [sicr](https://github.com/dskowasch/sicr) 1.1.1: Wie findet man Sonderschäden sinnvoll, statt sie im
Plot auszusuchen?

**Zum Lesen: [paper/sonderschaeden.pdf](paper/sonderschaeden.pdf)** (14 Seiten, Empfehlung auf Seite 1 und 2)

## Ergebnis in Kürze

- Ein überdurchschnittlich großer Schaden ist Sonderschaden, sobald der Pool ihn schlechter schätzt als eine Einzeleinschätzung. Hat diese einen relativen Fehler
  `rho`, liegt die Grenze bei **mittlere Poolreserve / (1 − rho)**, bei `rho` = 30 % also beim 1,43-Fachen.
- Auf den Beispieldaten findet die Regel alle fünf Sonderschäden der Vignette und einen Grenzfall. Es sind die sechs größten Reserven, ein Beleg für die
  Regel ist das also kaum.
- Nimmt man große Schäden nur aus dem Bestand, zählen sie im Pool weiter mit. Im Basisfall der Simulation ist der gesamte Best Estimate dann 21 % zu hoch und
  nicht genauer als ohne Sonderschäden. Abhilfe: die zweite Grenze (`fixpoint_limit()`) als zusätzliche Reserveklasse, wenn es genug große Schäden gibt,
  sonst ein Abzug bei den übrigen Schäden (Abschnitt 7). Er hängt an der Elastizität `gamma`: in den Beispieldaten 1,8 bis 3,9 Mio.
- Mit Abzug ist die Grenze nicht mehr optimal, sondern eine Faustregel. Ist der Best Estimate proportional zur Reserve, schätzt die Poolquote mal Reserve
  den einzelnen Schaden im Basisfall sogar ohne Sonderschäden besser. Für das Portfolio ist Satz 1 mit Abzug nur genauer, wenn die Einzeleinschätzungen
  gut sind und der Pool nicht groß ist. Dann hilft jede weitere Einzeleinschätzung; wie viele man macht, ist eine Frage des Aufwands.
- Gibt es für alle Schäden der obersten Klasse eigene, im Mittel richtige Einschätzungen, ist das im Basisfall der Simulation besser als jede Grenze.
- `Reserve2BE_percentage` bewegt den Best Estimate stärker als die genaue Lage der Grenze.

`rho` ist eine Annahme. 0,3 ist eine Setzung, keine Messung; bei 0,6 bleiben in den Beispieldaten nur zwei Sonderschäden.

## Benutzen

```r
library(sicr)                      # 1.1.1 oder aktuar3
source("R/sonderschaeden.R")       # nur base R

kandidaten <- find_special_claims(extended_claims_data, first_orig_year = 1989, last_orig_year = 2023,
                                  years_for_pools = 2014:2023, start_of_tail = 17, end_of_tail = 50,
                                  rho = 0.3, inflation = 0.03)
kandidaten[kandidaten$Reason != "", ]
```

`Reason` ist `size` (Reserve über der Grenze) oder `thin pool` (zu wenige Vergleichsschäden, einzeln prüfen).
`Individual_better` zeigt, wo die Einzeleinschätzung nach Satz 1 besser ist, auch bei kleinen Schäden. `fixpoint_limit()` gibt die
Grenze, die man als zusätzliche oberste Reserveklasse einträgt, `fill_thin_pools()` füllt deren leere Pools behelfsweise; `implied_tolerance()` hilft bei der Wahl von `rho`.

## Nachrechnen

Alle Skripte aus dem Repo-Verzeichnis starten, zusammen etwa zwei bis drei Minuten. Ergebnisse liegen in `analyse/ergebnisse/`.

| Skript | Inhalt | braucht |
|---|---|---|
| `tests/test_sonderschaeden.R` | Tests der Formeln | base R, mit sicr auch die Beispieldaten |
| `analyse/simulation.R` | Vergleich der Verfahren bei bekannter Wahrheit | base R |
| `analyse/anzahl.R` | Wie viele Schäden einzeln schätzen, wenn der Rest nach Reserve bewertet wird | base R |
| `analyse/beispiel.R` | Kandidaten, Stabilität, Empfindlichkeit, Rückvergleich | sicr |
| `analyse/varianten.R` | Wirkung auf den Best Estimate, Abzug | [aktuar3](https://github.com/56eli/aktuar3) (`exact = TRUE`) |
| `analyse/abbildungen.R` | Abbildungen des Papers, nach den anderen Skripten | sicr, ggplot2 |

## Wie es zu diesem Ergebnis kam

Für alle, die sicr 1.1.1 kennen und nachvollziehen wollen, was hier passiert ist. Am Paket sicr selbst wurde nichts geändert. Text, Code und Reviews stammen
von Claude (KI) in zwei getrennten Sitzungen, die sich gegenseitig geprüft haben. Eine unabhängige fachliche Prüfung durch einen Aktuar ist hier nicht dokumentiert.

**Ausgangsfrage.** sicr gibt allen Schäden der obersten Reserveklasse im selben Entwicklungsjahr denselben Best Estimate, egal ob die Reserve 1,7 oder 6,1 Mio.
beträgt. Sehr große Schäden nimmt man deshalb als Sonderschäden heraus, bisher nach Augenmaß mit `plot_identify_special_claims()`. Gesucht war eine Regel dafür.

### Verlauf

| Schritt | Was dazukam | Was sich als falsch oder zu stark erwies |
|---|---|---|
| 1. Erste Fassung ([PR 4](https://github.com/56eli/aktuar6/pull/4)) | Grenze aus Satz 1: Sonderschaden ab dem 1,43-Fachen der mittleren Poolreserve. Zweite Grenze (Satz 2), wenn auch der Pool abgeschnitten wird. | |
| 2. Erster Review (PR 4) | Satz 2 gilt auch, wenn es extrem große Schäden gibt. Leere Pools werden aufgefüllt. | Der Rückvergleich nutzte Wissen, das man damals noch nicht hatte. Die Mischung braucht eine echte eigene Einschätzung. |
| 3. Zweiter Review (PR 4) | Empfehlung je nach Datenlage | „Die Doppelzählung ist in den Beispieldaten klein“ war nicht haltbar: Das Ergebnis hing daran, wie man leere Pools auffüllt. |
| 4. Dritter Review ([PR 5](https://github.com/56eli/aktuar6/pull/5)) | Abzug bei den übrigen Schäden | Die Empfehlung, den Pool bei wenig Daten einfach zu lassen, war in der Simulation nicht besser als ganz ohne Sonderschäden. Der Rückvergleich bevorzugte die Quote. `rho` = 0,3 war schwächer begründet als dargestellt. |
| 5. Gegenprüfung ([PR 6](https://github.com/56eli/aktuar6/pull/6)) | Abzug mit `gamma`; Vergleich mit „alle Schäden nach Reserve bewerten“ | Mit Abzug ist die Grenze aus Satz 1 nicht mehr optimal. PR 5 hatte das übersehen. |
| 6. Prüfung der Gegenprüfung (PR 6) | Rechnung, wann sich eine weitere Einzeleinschätzung lohnt | „Satz 1 mit Abzug ist besser, außer bei großem Pool“ war zu günstig: Auch bei schlechten Einzeleinschätzungen verliert er. |

### Wo die beiden Sitzungen uneinig waren

**1. Zählen die großen Schäden doppelt, und was tut man dagegen?** Nimmt man einen großen Schaden heraus, bleibt seine Vergangenheit im Pool und hebt den Best Estimate der übrigen.
Die erste Sitzung hielt den Effekt zuerst für klein, dann für nicht bestimmbar, und wollte den Pool notfalls lassen. Die zweite zeigte, dass der Best Estimate in der Simulation dann 21 % zu hoch ist, und schlug den Abzug vor.
*Ergebnis:* Der Abzug bleibt. In den Beispieldaten sind es je nach `gamma` 1,8 bis 3,9 Mio., grob geschätzt.

**2. Ist die Grenze mit Abzug noch die beste?** Die zweite Sitzung empfahl Satz 1 mit Abzug, ohne das zu prüfen. Die erste wandte ein: Mit Abzug bekommen große Schäden auch im Pool einen höheren Wert, also fällt der Grund für genau diese Grenze weg.
*Ergebnis:* Der Einwand stimmt. Satz 1 ist mit Abzug nur eine Faustregel.

**3. Braucht man dann überhaupt Sonderschäden?** Man kann auch alle Schäden nach ihrer Reserve bewerten und keinen herausnehmen. Fehler des gesamten Best Estimates in der Simulation:

| | Satz 1 mit Abzug | alle nach Reserve, keine Sonderschäden |
|---|---|---|
| Basisfall (Pool mit 40 Schäden) | **12 %** | 16 % |
| kleiner Pool (10 Schäden) | **19 %** | 30 % |
| großer Pool (200 Schäden) | 8 % | **7 %** |
| ungenaue Einzeleinschätzungen (`rho` = 0,6) | 19 % | **16 %** |
| Einzeleinschätzungen 30 % zu hoch | 19 % | **16 %** |

*Ergebnis:* Es kommt darauf an, wie gut die Schadenabteilung schätzt und wie groß der Pool ist. Sind die Einschätzungen gut und ist der Pool nicht groß, hilft jede weitere, am besten vom größten Schaden abwärts.
Eine optimale Größengrenze gibt es dann nicht, nur eine Frage des Aufwands.

### Was über alle Runden gleich blieb

- Satz 1 bis 3 selbst. Geändert haben sich ihre Voraussetzungen und was man daraus empfiehlt.
- Die Auswahl in den Beispieldaten bei `rho` = 0,3: die fünf Sonderschäden der Vignette und Claim#3662.
- Die Quote `Reserve2BE_percentage` wirkt stärker als die Auswahl: 0,8 statt der Poolquote macht 11,4 Mio. aus.

### Was offen ist

- **`rho`:** Wie genau Einzeleinschätzungen sind, weiß man erst, wenn man sie mit Datum speichert und später mit dem Aufwand vergleicht. Davon hängt fast alles ab.
- **`gamma`:** Wie stark der Best Estimate mit der Reserve wächst, ist nur grob geschätzt (0,79, Spanne 0,49 bis 1,05).
- **Rückversicherung:** Alle Regeln gelten für das Brutto. Für den XL-Anteil ist der Abzug nicht untersucht.
- **Umsetzung:** sicr 1.1.1 kennt keinen Abzug. Man muss ihn nach der Rechnung selbst abziehen.

### Begriffe

| Begriff | Bedeutung |
|---|---|
| `rho` | relativer Fehler einer Einzeleinschätzung; 0,3 heißt: typischerweise 30 % daneben |
| `gamma` | 1: doppelte Reserve, doppelter Best Estimate; 0: die Reservehöhe ist egal |
| Poolquote | Best Estimate des Pools geteilt durch die mittlere Reserve der Vergleichsschäden |
| Abzug | Best Estimate der übrigen Schäden aus dem Pool minus ihr Wert nach Reservehöhe |

## Früherer Inhalt

Dieses Repo enthielt das Offline-Zip aus [aktuar5](https://github.com/56eli/aktuar5), letzter Stand Commit
[`90ab133`](https://github.com/56eli/aktuar6/tree/90ab133). Das aktuelle Zip kommt aus aktuar4:
[sicrcpp-offline.zip](https://56eli.github.io/aktuar4/offline/sicrcpp-offline.zip). Übersicht aller aktuar-Repos:
[Projektkarte](https://github.com/56eli/aktuar4/blob/main/doku/PROJEKTKARTE.md).
