# sicrcpp offline – Anleitung

> **Archiviert am 2026-12-20, in [aktuar4](https://github.com/56eli/aktuar4) aufgegangen.** Das Offline-Zip kommt
> jetzt aus aktuar4, neuer, mit Anleitung im Zip (`LIESMICH.txt`):
> [sicrcpp-offline.zip](https://56eli.github.io/aktuar4/offline/sicrcpp-offline.zip), dieselbe Seite als
> [Rechner](https://56eli.github.io/aktuar4/rechner/). Übersicht:
> [Projektkarte](https://github.com/56eli/aktuar4/blob/main/doku/PROJEKTKARTE.md).

Mit diesem Paket rechnen Sie `sicrcpp` (aus [aktuar5](https://github.com/56eli/aktuar5)) auch dort, wo Windows das
Installieren nicht erlaubt – zum Beispiel bei der Meldung „Eine Anwendungssteuerungsrichtlinie hat diese Datei
blockiert“.

Sie brauchen nur R (mit oder ohne RStudio) und einen Browser. Sie installieren nichts, brauchen kein Rtools und
keinen Internetzugang. Ihre Daten bleiben auf Ihrem Rechner.

## 1. Herunterladen

[**sicrcpp-offline.zip herunterladen**](https://github.com/56eli/aktuar6/releases/download/offline/sicrcpp-offline.zip)
(etwa 80 MB).

Die Datei mit einem Rechtsklick → „Alle extrahieren …“ entpacken, zum Beispiel nach `Dokumente\sicrcpp-offline`.
Wichtig: wirklich entpacken, nicht nur im Zip-Fenster öffnen.

## 2. Starten

1. RStudio öffnen.
2. „File“ → „Open File …“ → im entpackten Ordner die Datei **`start.R`** öffnen.
3. Oben rechts über dem Skript auf **„Source“** klicken.

Ihr Browser öffnet die Seite „sicrcpp offline“. Nach einigen Sekunden steht oben rechts „Bereit“.

Ohne RStudio geht es auch in der R-Konsole (Pfad anpassen, mit `/` statt `\`):

```r
source("C:/Users/IhrName/Documents/sicrcpp-offline/start.R")
```

Die Seite funktioniert, solange R geöffnet ist. Zum Beenden einfach R bzw. RStudio schließen.

## 3. Rechnen

Die Seite hat vier Teile:

1. **Dateien:** Ihre Eingabedateien (z. B. CSV oder Excel) auf die Seite ziehen oder auswählen. Sie liegen
   danach im Ordner `daten/`; mit × entfernen Sie eine Datei wieder.
2. **R-Skript:** Hier steht ein Beispiel, das mit den mitgelieferten Beispieldaten rechnet. Sie können es
   ändern oder ein eigenes Skript hineinkopieren. Ihre Änderungen bleiben im Browser gespeichert;
   „Beispiel laden“ holt das Beispiel zurück. **Ausführen** (oder Strg+Enter) startet die Rechnung.
3. **Ausgabe:** wie in der R-Konsole. Während `sicr()` rechnet, zeigt ein Balken den Fortschritt (mit
   `progress = TRUE`, der Voreinstellung). Am Ende steht die Laufzeit, z. B. „Fertig in 0:03.612“
   (Minuten:Sekunden.Millisekunden). Bei einem Fehler steht dort die Zeile des Skripts, und sie ist im Skript rot
   markiert.
4. **Ergebnisse:** Alles, was Ihr Skript in den Ordner `ergebnis/` schreibt, können Sie hier herunterladen –
   das Beispiel erzeugt `sicr_beispiel.xlsx` und `sim_result.rds`. „Alle herunterladen“ gibt alles als eine
   Zip-Datei.

Eigene Daten lesen und Ergebnisse speichern, zum Beispiel:

```r
schaeden <- read.csv2("daten/schaeden.csv")
openxlsx2::wb_save(wb, "ergebnis/ergebnis.xlsx")
```

## Gut zu wissen

- **Wo wird gerechnet?** In Ihrem Browser, mit einem eigenen R (webR). Das R in RStudio liefert nur die Seite aus;
  dafür nutzt `start.R` den eingebauten Hilfe-Server von R, der sonst die R-Hilfe anzeigt. Er ist nur von Ihrem
  eigenen Rechner aus erreichbar.
- **Gleiche Ergebnisse?** Ja. Bei jedem Bau wird das Beispiel im Browser und normal in R gerechnet und
  verglichen (mittlere Abweichung höchstens 1e-12, also weit unter einem Cent pro Million).
- **Schnell?** Langsamer als normal installiertes R, für übliche Läufe aber brauchbar.
- **Welche Pakete gibt es im Browser?** `sicrcpp` und alles, was es braucht (data.table, dplyr, tidyr, openxlsx2,
  ggplot2 …). Andere Pakete lassen sich offline nicht nachladen.
- **IT-Abteilung:** Die Seite führt Code im Browser aus, wie jede Website, und umgeht keine Sperre. Auf einem
  Firmenrechner trotzdem bitte die IT informieren.

## Wenn etwas nicht klappt

| Was Sie sehen | Was hilft |
|---|---|
| „app/index.html fehlt neben start.R“ | Den Ordner vollständig entpacken und `start.R` aus dem entpackten Ordner öffnen. |
| Der Browser öffnet sich nicht | Die Adresse aus der R-Konsole (`http://127.0.0.1:…`) in den Browser kopieren. |
| Seite bleibt bei „Start 1/3 …“ oder „Start 2/3 …“ | Aktuellen Edge, Chrome oder Firefox verwenden; Seite neu laden. |
| „Diese Seite ist nicht erreichbar“ | R wurde geschlossen: `start.R` erneut ausführen. |

## Für Entwickler

Der Ordner wird in GitHub Actions gebaut (`.github/workflows/offline.yml`) aus einem festen Stand von aktuar5
(Zeile `AKTUAR5`). Der Lauf testet ihn im Browser ohne Netz und gegen das native Ergebnis und ersetzt danach die
Datei im Release `offline`. Die Dateien dazu liegen in `offline/`.
