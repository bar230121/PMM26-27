# Aufgabe KM7-02 — Der Chi-Quadrat-Test

Name: Lada Baric &nbsp;&nbsp;&nbsp; Abgabe: 04.12.2026

**Lektüre:** Navarro, [Learning Statistics with R](https://learningstatisticswithr.com/12-chisquare.html)
(Pflicht) — **Kap. 12, Chi-Quadrat-Tests**. Voraussetzung ist
[Lektion KM5-02](../KM5-02-binomialverteilung-und-annahmeschwelle/lesson.html)
(Binomialverteilung) — der Anpassungstest ist ihre Anwendung.

> **Setup-Ritual:** RStudio-Projekt `pmm-km7-02`, Skript `analyse.R`.
> **Daten:** `daten/betriebsdaten.csv` (aus `assets/betriebsdaten.csv` ins
> Projekt kopiert) — Sollmaß 10,00 mm, Toleranz ± 0,15 mm. Gültige
> Messungen: 116 (vier fehlen und werden NA).

---

## Beispiel 1: Die Chi-Tests an den Betriebsdaten

### 1a. Der Datensatz

```r
library(tidyverse)
daten <- read_csv("daten/betriebsdaten.csv") |>
  mutate(iok = if_else(is.na(masse_mm), NA,
              if_else(round(abs(masse_mm - 10), 10) > 0.15,
                      "ausserhalb", "in_Toleranz")))
tab <- table(daten$maschine, daten$iok)
tab
addmargins(tab)      # dieselbe Tabelle mit Randsummen
```

```
     ausserhalb in_Toleranz
  M1          0          37
  M2          0          39
  M3          4          36
```

```
      ausserhalb in_Toleranz Sum
  M1           0          37  37
  M2           0          39  39
  M3           4          36  40
  Sum          4         112 116
```

> **Lies die Gesamtsumme an der richtigen Stelle:** unten rechts stehen
> **116** (alle auswertbaren Messungen). Die **112** in derselben Zeile ist
> die *Spaltensumme* „in Toleranz" (37 + 39 + 36), die **4** die
> Spaltensumme „ausserhalb". Die vier fehlenden Messungen stehen gar nicht
> in der Tabelle — `table()` lässt sie weg.

### 1b. Vorhersagen (ohne R — erst hinschreiben!)

1. Wie viele Messungen wertet der Test insgesamt aus? Warum nicht 120 — und
   warum ist die 112 aus der Spalte „in Toleranz" nicht die Gesamtzahl?

   **Antwort:** Der Test wertet insgesamt **116** Messungen aus (Wert unten rechts). Es sind nicht 120, weil 4 Messungen fehlen (`NA`) und `table()` fehlende Werte weglässt. Die **112** ist nur die Spaltensumme der Kategorie „in_Toleranz“ (37 + 39 + 36); rechnet man die **4** Ausschussteile aus der Spalte „ausserhalb“ dazu, ergibt das 112 + 4 = **116**.

2. Wie viele Ausschusteile wären bei **Unabhängigkeit** (H0) in Zeile M1
   zu erwarten? Rechne die Formel von Hand:
   erwartet = (Zeilensumme · Spaltensumme) / Gesamtsumme.

   **Antwort:** `erwartet(M1, ausserhalb) = (37 · 4) / 116 = 148 / 116 ≈ 1,2759` (rund **1,28** Ausschussteile).

3. Wie viele der sechs Zellen liegen erwartungsgemäß unter 5? Die Regel
   verlangt mindestens 80 % ≥ 5. Ist sie hier erfüllt? Welches
   Testverfahren folgt daraus?

   **Antwort:** **3 von 6 Zellen** liegen unter 5 (alle drei Zellen in der Spalte „ausserhalb“: M1 ≈ 1,28, M2 ≈ 1,34, M3 ≈ 1,38; in „in_Toleranz“ liegen alle drei über 5). Damit sind nur **50 % ≥ 5** — die 80-%-Regel ist **nicht erfüllt**. Daraus folgt, dass statt des reinen Chi-Quadrat-Tests der **exakte Test nach Fisher** (`fisher.test()`) verwendet werden sollte.

### 1c. Die Teststatistik von Hand

Berechne den Beitrag jeder der drei Zellen in der Spalte „außerhalb":

| Zelle | beobachtet | erwartet | Beitrag |
|-------|-----------|----------|---------|
| M1 außerhalb | 0 | 1,2759 | 1,2759 |
| M2 außerhalb | 0 | 1,3448 | 1,3448 |
| M3 außerhalb | 4 | 1,3793 | 4,9793 |

Vergleiche mit R und begründe, welche Zelle den größten Beitrag liefert —
ist es die mit der größten relativen Abweichung oder die mit dem kleinsten
Nenner?

**Antwort:** Die Handrechnung stimmt exakt mit R überein (`round((tab - erwartet)^2 / erwartet, 4)` liefert in der Spalte `ausserhalb` `1.2759`, `1.3448`, `4.9793`, und zusammen mit den drei Beiträgen aus `in_Toleranz` `0.0456 + 0.0480 + 0.1778` ergibt sich `X² = 7,8714`). Den größten Beitrag liefert **M3 außerhalb** (`4,9793`) wegen der **größten relativen Abweichung** (`(4 − 1,3793) / 1,3793 ≈ +190 %`, fast das Dreifache des Erwartungswerts), nicht wegen des kleinsten Nenners — denn der Nenner bei M3 (`1,3793`) ist sogar der größte der drei Außerhalb-Zellen.

```r
erwartet <- outer(rowSums(tab), colSums(tab)) / sum(tab)
round((tab - erwartet)^2 / erwartet, 4)
```

### 1d. Unabhängigkeitstest

```r
chisq.test(tab)
fisher.test(tab)
```

- X², df, p-Wert (Chi), p-Wert (Fisher)?
  - **X² = 7,8714**, **df = 2**, **p-Wert (Chi) = 0,01953**, **p-Wert (Fisher) = 0,03347**
- Warum weichen die beiden p-Werte leicht ab?
  - Der Chi-Quadrat-Test nutzt eine stetige Näherung über die Chi-Quadrat-Verteilung, die bei kleinen erwarteten Häufigkeiten (< 5) ungenau wird; `fisher.test()` berechnet den **exakten** p-Wert direkt über die hypergeometrische Verteilung bei festen Randsummen.
- Wie berechnet man die df? Zeige Formel und Zahlen.
  - `df = (Zeilen − 1) · (Spalten − 1) = (3 − 1) · (2 − 1) = 2 · 1 = 2`.
- R gibt eine Warnung aus. Schreib sie wörtlich auf.
  - `Warnmeldung: In chisq.test(tab) : Chi-Quadrat-Approximation kann inkorrekt sein`
- Übersetze den Chi-p-Wert in einen deutschen Satz, in dem die Zahl 0,0195
  vorkommt. Was folgt daraus für H0?
  - Unter der Annahme von Unabhängigkeit (H0: alle drei Maschinen haben dieselbe Ausschusswahrscheinlichkeit) beträgt die Wahrscheinlichkeit, rein zufällig eine mindestens so starke Abweichung wie die beobachtete zu erhalten, **0,0195** (rund 1,95 %). Da `0,0195 < 0,05` ist, wird H0 auf dem 5-%-Niveau verworfen — Maschine und Ausschussquote hängen statistisch zusammen.

### 1e. Anpassungstest

Der Kunde gibt eine Sollquote von **10 % Ausschuss** vor. Rechne den
Anpassungstest für alle drei Maschinen:

```r
quoten <- daten |> filter(!is.na(masse_mm)) |>
  group_by(maschine) |>
  summarise(n = n(), aus = sum(iok == "ausserhalb"),
            .groups = "drop") |>
  mutate(in_toleranz = n - aus)

lapply(split(quoten, quoten$maschine), function(q) {
  suppressWarnings(
    chisq.test(c(q$in_toleranz, q$aus), p = c(0.9, 0.1)))
})
```

| Maschine | beobachtet | erwartet | X² | p-Wert |
|----------|-----------|----------|--------|--------|
| M1 | 37 / 0 | 33,3 / 3,7 (n = 37) | 4,1111 | 0,0426 |
| M2 | 39 / 0 | 35,1 / 3,9 (n = 39) | 4,3333 | 0,0374 |
| M3 | 36 / 4 | 36,0 / 4,0 (n = 40) | 0 | 1 |

Welche Maschinen fallen statistisch auf, in **welche Richtung** weichen sie
ab — und wie erkennst du das, wenn der Test nur einen p-Wert liefert?
Erkläre in drei Sätzen, warum ein Anpassungstest gegen eine Sollverteilung
**kein** Güteurteil über den Prozess ist.

**Antwort:** Statistisch auffällig (p < 0,05) sind **M1** (`p = 0,0426`) und **M2** (`p = 0,0374`), während **M3** (`p = 1`) exakt der 10-%-Vorgabe entspricht. M1 und M2 weichen in die **gute Richtung** ab (0 Ausschussteile statt erwarteter 3,7 bzw. 3,9); diese Richtung erkennt man nicht am ungerichteten p-Wert, sondern erst durch den Vergleich der beobachteten mit den erwarteten Häufigkeiten.

Der Anpassungstest prüft ausschließlich, ob die beobachtete Aufteilung von einer Sollverteilung abweicht, ohne zwischen „besser“ und „schlechter“ zu unterscheiden. Deshalb schlagen gerade die fehlerfreien Maschinen M1 und M2 signifikant an, während M3 mit 10 % Ausschuss unauffällig bleibt. Außerdem sagt ein solcher Häufigkeitstest nichts über die Streuung der Messwerte innerhalb der Toleranz, die Prozessfähigkeit oder die wirtschaftliche Bedeutung der Abweichung aus.

### 1f. Voraussetzungen prüfen

1. Welche der sechs erwarteten Häufigkeiten liegen unter 5? Wie viele
   Prozent der Zellen sind das?

   **Antwort:** Alle drei erwarteten Häufigkeiten der Spalte „ausserhalb“ liegen unter 5: M1 (`1,28`), M2 (`1,34`) und M3 (`1,38`). Das sind **3 von 6 Zellen = 50 %**.

2. Ist die 80-%-Regel erfüllt? Was bedeutet das für die Verlässlichkeit von
   `p = 0,0195`?

   **Antwort:** Nein, da nur 50 % der Zellen ≥ 5 sind (verlangt: mindestens 80 %). Dadurch ist `p = 0,0195` nur eine unzuverlässige Näherung (der exakte Fisher-Test liefert `p = 0,0335`).

3. R warnt auch beim Anpassungstest. Führe ihn ohne `suppressWarnings()`
   aus, notiere den Wortlaut und begründe, was daraus für alle p-Werte aus
   1e folgt.

   **Antwort:** Wortlaut (für alle drei Maschinen): `Warnmeldung: In chisq.test(c(q$in_toleranz, q$aus), p = c(0.9, 0.1)) : Chi-Quadrat-Approximation kann inkorrekt sein`. Bei allen drei Maschinen liegt die erwartete Ausschusszahl unter 5 (`3,7`, `3,9`, `4,0` — jeweils 50 % der zwei Zellen < 5), weshalb alle p-Werte aus 1e nur Näherungen sind und mit einem exakten Binomialtest (`binom.test()`) überprüft werden sollten.

### 1g. Kapitel-Check (Navarro Kap. 12)

1. Nenne die **drei** Voraussetzungen des Chi-Quadrat-Tests und prüfe,
   welche in diesem Datensatz erfüllt sind.

   **Antwort:**
   1. **Kategoriale Häufigkeiten:** Es müssen gezählte Anzahlen in Kategorien vorliegen (keine Messwerte oder reinen Prozentzahlen) — **erfüllt**.
   2. **Unabhängigkeit der Beobachtungen:** Jedes Teil darf nur einmal gezählt werden und Beobachtungen müssen voneinander unabhängig sein — **mit Einschränkung erfüllt** (116 einzelne Teile, allerdings stammen jeweils 4 Teile pro Maschine aus derselben Charge).
   3. **Ausreichende erwartete Zellhäufigkeiten:** Mindestens 80 % der erwarteten Zellen ≥ 5 (keine < 1) — **nicht erfüllt** (weder in `tab` mit 50 % < 5 noch im Anpassungstest mit Erwartungswerten 3,7 / 3,9 / 4,0).

2. Erkläre den Unterschied zwischen Unabhängigkeitstest und
   Anpassungstest: Welche Frage stellt welcher, und wie wird der Unterschied
   in R am Aufruf sichtbar?

   **Antwort:** Der **Unabhängigkeitstest** fragt, ob zwei kategoriale Merkmale zusammenhängen, und bekommt in R eine Kontingenztafel bzw. Matrix übergeben (`chisq.test(tab)`). Der **Anpassungstest** fragt, ob die Häufigkeiten eines einzelnen Merkmals zu einer vorgegebenen Sollverteilung passen, und bekommt in R einen Zählvektor und den Wahrscheinlichkeitsvektor `p` übergeben (`chisq.test(x, p = ...)`).

3. Ein Kollege sagt: „Der Chi-Test sagt, dass M3 schlecht ist, weil
   0,0195 < 0,05." Hat er recht? Begründe in zwei Sätzen — denke an die
   Richtung und daran, was ein Anpassungstest gerade **nicht** kann.

   **Antwort:** Nein, er hat nicht recht: Der Unabhängigkeitstest mit `p = 0,0195` zeigt nur, dass sich die drei Maschinen insgesamt unterscheiden, aber nicht, welche Maschine „schlecht“ ist (die Richtung sieht man erst in den Zellen). Auch ein Anpassungstest bewertet keine Prozessgüte, sondern nur den Abstand zu einer Vorgabe — gegen 10 % Ausschuss wäre M3 mit `p = 1` sogar unauffällig, während die fehlerfreien Maschinen M1 und M2 signifikant abweichen.

### 1h. Ergebnis sichern

Die Kreuztabelle soll als Datei abgegeben werden — nicht als Screenshot.

```r
# Testform -> Dateiform: Labels werden eine Spalte
urxn <- as.data.frame.matrix(tab) |>
  rownames_to_column("maschine")

dir.create("ergebnisse", showWarnings = FALSE)
write_csv(urxn, "ergebnisse/kreuztabelle.csv")
```

1. Öffne die Datei im Editor. Steht `maschine` als erste Spalte drin, und
   stimmen die sechs Zahlen?

   **Antwort:** Ja, [ergebnisse/kreuztabelle.csv](ergebnisse/kreuztabelle.csv) beginnt mit der Spalte `maschine` (`maschine,ausserhalb,in_Toleranz`) und enthält alle sechs Zahlen korrekt (`M1: 0 / 37`, `M2: 0 / 39`, `M3: 4 / 36`).

2. Warum scheitert `write_csv(tab, "tab.csv")`, und warum verliert
   `write.csv(tab, "tab.csv", row.names = FALSE)` die Maschinen **ohne**
   Fehlermeldung?

   **Antwort:** `write_csv(tab, ...)` scheitert mit `Error in write_delim(...): is.data.frame(x) ist nicht TRUE`, weil `tab` ein `table`-Objekt und kein Data Frame ist. `write.csv(tab, ..., row.names = FALSE)` wandelt `tab` intern in einen Data Frame um und lässt wegen `row.names = FALSE` die Zeilennamen (`M1`, `M2`, `M3`) stillschweigend weg.

3. Lies die Datei zurück, mach die Labelspalte zu Zeilennamen
   (`column_to_rownames()`) und teste erneut. Kommt `X-squared = 7.871`
   heraus?

   **Antwort:** Ja, beim Zurücklesen über `read_csv("ergebnisse/kreuztabelle.csv") |> column_to_rownames("maschine") |> as.matrix()` liefert `chisq.test()` exakt `X-squared = 7.8714` (`df = 2`, `p-value = 0.01953`).

4. Zusatz: Schreibe das Testergebnis als einzeilige CSV
   (`broom::tidy(res)`) und die erwarteten Häufigkeiten als
   `ergebnisse/erwartet.csv`. Was fehlt in der Datei, wenn du
   `row.names = FALSE` vergisst?

   **Antwort:** Beide Dateien wurden in [analyse.R](analyse.R) erzeugt ([ergebnisse/testergebnis.csv](ergebnisse/testergebnis.csv) und [ergebnisse/erwartet.csv](ergebnisse/erwartet.csv)). Vergisst man bei `write.csv(erwartet, ...)` die Option `row.names = FALSE`, fehlt in der Kopfzeile der **Spaltenname** der ersten Spalte (sie wird als leerer String `""` geschrieben); verwendet man `write.csv(..., row.names = FALSE)` ohne vorheriges `rownames_to_column("maschine")`, fehlen umgekehrt die Maschinennamen (`M1`, `M2`, `M3`).

---

## Beispiel 2: Selbsttest im WÜ-Format

Acht Fragen, vier Optionen, **0 bis 4 richtig**. Erst alle Antworten
ankreuzen, dann die Musterlösung lesen.

**2.1** Worauf arbeitet der Chi-Quadrat-Test?

- [x] Auf Häufigkeiten in Kategorien
- [ ] Auf Messwerten wie `masse_mm`
- [ ] Auf Prozentzahlen ohne Fallzahl
- [ ] Auf Mittelwerten zweier Gruppen

**2.2** Wie lautet die erwartete Häufigkeit einer Zelle unter H0?

- [x] (Zeilensumme · Spaltensumme) / Gesamtsumme
- [ ] (beobachtet − erwartet)² / erwartet
- [ ] Gesamtsumme / Anzahl der Zellen
- [ ] Spaltensumme / Zeilensumme

**2.3** Eine 3×2-Tabelle hat wie viele Freiheitsgrade?

- [x] 2
- [ ] 6
- [ ] 5
- [ ] 3

**2.4** `chisq.test()` liefert `X² = 7,871`, `df = 2`, `p = 0,0195`. Welche
Aussagen sind richtig?

- [x] Ohne Zusammenhang wäre eine so große Abweichung in rund 2 % der Fälle zu sehen
- [x] H0 wird verworfen
- [ ] Die Wahrscheinlichkeit, dass der Zusammenhang falsch ist, beträgt 1,95 %
- [ ] In 1,95 % aller künftigen Chargen liefert M3 so viele Ausschussteile

**2.5** M1 hat 0 Ausschussteile in 37 Messungen, die Sollquote ist 10 %. Der
Anpassungstest ergibt `p = 0,043`. Welche Aussagen sind richtig?

- [x] Die Maschine weicht statistisch von der Vorgabe ab
- [x] Die Abweichung geht in die gute Richtung, das sagt der Test aber nicht
- [ ] Die Maschine ist besser als die Vorgabe, der Test bestätigt das
- [ ] H0 wird nicht verworfen, weil 0 Fehler die Vorgabe übertreffen

**2.6** Die 80-%-Regel ist verletzt. Was folgt?

- [x] `fisher.test()` ist die passende Alternative
- [x] Der p-Wert aus `chisq.test()` ist nur eine Näherung, die hier nicht trägt
- [ ] `correct = FALSE` behebt das Problem
- [ ] Man darf den Chi-Test unverändert als exakt interpretieren

**2.7** Welche Aussagen über die beiden Testtypen sind richtig?

- [x] Der Unabhängigkeitstest fragt, ob zwei Merkmale zusammenhängen
- [x] Der Anpassungstest fragt, ob eine Verteilung zu einer Sollverteilung passt
- [ ] Beide Tests beantworten dieselbe Frage
- [ ] Der Anpassungstest erkennt nur Abweichungen in die schlechte Richtung

**2.8** Welche Aussage ist richtig? (Es kann auch keine sein.)

- [ ] Der Chi-Test sagt, welche Maschine die beste ist
- [ ] `p = 0,0195` heißt rund 2 % Irrtumswahrscheinlichkeit
- [ ] `fisher.test()` ist nur für metrische Daten gedacht
- [ ] Bei 0 Ausschussteilen ist ein Test immer nicht signifikant

### Musterlösung

| Frage | Lösungsmenge | Kurzbegründung |
|---|---|---|
| 2.1 | 1 | Der Test vergleicht Anzahlen in Kategorien; Messwerte gehören in den t-Test. |
| 2.2 | 1 | Die Randsummen erzwingen die Erwartung: Zeile · Spalte / Gesamt. |
| 2.3 | 1 | df = (3 − 1) · (2 − 1) = 2 — nur frei wählbare Zellen zählen. |
| 2.4 | 1, 2 | rund 2 % ist die Wahrscheinlichkeit unter H0; daraus folgt Verwerfen. Optionen 3 und 4 vertauschen p-Wert mit Irrtumswahrscheinlichkeit bzw. Prognose. |
| 2.5 | 1, 2 | Erwartet waren 3,7 Fehler, beobachtet 0 — eine Abweichung, aber ohne Richtungsurteil. |
| 2.6 | 1, 2 | Bei zu kleinen Erwartungswerten ist Fisher exakt; `correct = FALSE` versteckt das Problem nur. |
| 2.7 | 1, 2 | Zwei verschiedene Fragen, zwei verschiedene Tests. |
| 2.8 | — | Keine der vier Aussagen stimmt (0 Richtige als Extremfall). |

---

## Beispiel 3: Transfer — Wareneingang und Schichtbetrieb

Ein Betrieb bekommt Bauteile von drei Lieferanten. Die Sollverteilung laut
Rahmenvertrag ist **50 % / 30 % / 20 %**. In der letzten Lieferung waren es:

| Lieferant | A | B | C |
|---|---|---|---|
| Stück | 96 | 68 | 36 |

**3a)** Prüfe mit einem Anpassungstest, ob die Lieferung zur Sollverteilung
passt. Rechne zuerst die erwarteten Häufigkeiten von Hand, dann:

```r
beobachtet <- c(A = 96, B = 68, C = 36)
chisq.test(beobachtet, p = c(0.5, 0.3, 0.2))
```

Formuliere das Ergebnis in einem Satz und prüfe die 80-%-Regel.

**Antwort 3a:**
- Erwartete Häufigkeiten von Hand (bei `n = 96 + 68 + 36 = 200`):
  - **A:** `200 · 0,50 = 100`
  - **B:** `200 · 0,30 = 60`
  - **C:** `200 · 0,20 = 40`
- R-Ergebnis: `X² = 1,6267`, `df = 2`, `p = 0,4434`.
- Ergebnissatz: Mit `p = 0,4434 > 0,05` zeigt sich keine statistisch signifikante Abweichung der Lieferung von der vertraglichen Sollverteilung (50 % / 30 % / 20 %).
- 80-%-Regel: Alle drei erwarteten Häufigkeiten (`100`, `60`, `40`) sind ≥ 5 (100 % ≥ 5) — die Voraussetzung ist **erfüllt**.

**3b)** Zusätzlich wurde erfasst, ob ein Teil nachbearbeitet werden musste:

| Lieferant | nachbearbeitet | ohne Nacharbeit |
|---|---|---|
| A | 14 | 82 |
| B | 18 | 50 |
| C | 9 | 27 |

Führe den Unabhängigkeitstest durch (`chisq.test()`), gib X², df und p-Wert
an und prüfe die Voraussetzung. Welches Verfahren wählst du, wenn die
Voraussetzung verletzt ist — und warum?

**Antwort 3b:**
- R-Ergebnis: `X² = 3,9968`, `df = 2`, `p = 0,1356`.
- Voraussetzung: Die erwarteten Häufigkeiten sind A (`19,68` / `76,32`), B (`13,94` / `54,06`) und C (`7,38` / `28,62`) — alle 6 Zellen sind ≥ 5 (100 % ≥ 5), die 80-%-Regel ist also **erfüllt** (Fisher-Test zur Kontrolle: `p = 0,1363`).
- Alternative bei verletzter Voraussetzung: Den **exakten Test nach Fisher (`fisher.test()`)** (bzw. bei größeren Tafeln `simulate.p.value = TRUE`), da die Chi-Quadrat-Verteilung bei erwarteten Zellhäufigkeiten < 5 nur ungenau approximiert und der Fisher-Test ohne diese Großstichproben-Näherung direkt über die gegebenen Randsummen rechnet.

**3c)** Ein Kollege will aus dem signifikanten Ergebnis schließen, Lieferant
C sei der schlechteste. Nimm in drei Sätzen Stellung: Was sagt der Test,
was nicht — und welche Zusatzinformation bräuchtest du für ein
Lieferantenurteil?

**Antwort 3c:**
Zunächst ist der Test in 3b mit `p = 0,1356` gar nicht signifikant — und selbst ein signifikanter Unabhängigkeitstest sagt nur, dass Lieferant und Nacharbeitsquote zusammenhängen, nennt aber weder Richtung noch einen „schlechtesten“ Lieferanten. Zudem liegt der Nacharbeitsanteil bei Lieferant B mit `18 / 68 ≈ 26,5 %` sogar über jenem von Lieferant C (`9 / 36 = 25,0 %`; A: `14,6 %`), was zeigt, dass ein p-Wert allein keine Rangfolge ersetzt. Für ein fundiertes Lieferantenurteil bräuchte man Zusatzinformationen wie Schwere und Kosten der Nacharbeit, Losgrößen, Liefertreue sowie Angaben dazu, ob die Lieferanten unterschiedlich komplexe Bauteile fertigen.

---

## Zusatzprojekt: Femizide in Österreich

Ein echtes Projekt statt einer Übungstabelle: zwei Rohdatensätze, knapp
1 000 Zeilen Schmutz, drei Kreuztabellen und am Ende dieselben Tests wie in
Beispiel 1 — nur dass die Zahlen aus einer parlamentarischen Anfrage und
einer NGO-Zählung kommen und nicht aus einer Werkhalle.

Alles liegt in [`beispiele/femizide/`](beispiele/femizide/README.md), mit
eigenem Runbook:

```bash
cd beispiele/femizide
Rscript runbook.R
```

**Vertiefung (optional):** Die
[Methodik-Seite „Eine Frage, mehrere Antworten"](beispiele/femizide/methodik.html)
nimmt dieselbe Frage — wie viele Tatverdächtige welcher
Staatsangehörigkeit — und beantwortet sie siebenmal, jedes Mal mit einer
anderen Herangehensweise: nur zählen, mit Nenner rechnen, die Unsicherheit
dazuholen, eine Mindestgröße setzen, Gruppen bilden, das Alter bereinigen,
das Messinstrument wechseln. Lies einen Abschnitt deiner Wahl und
beantworte seine Quizfragen. Notiere danach in zwei Sätzen, welche Antwort
sich durch die Herangehensweise geändert hat — und welche nicht.

**Antwort (Abschnitte 2 & 3 — *Mit Nenner rechnen* / *Unsicherheit*, Quiz `zaehlen-rechnen-unsicherheit`):**
- Frage 1 („Eine Nationalität steht nach Rate ganz oben, nach Anzahl aber weit unten…“): **Ihre Bevölkerung in Österreich ist sehr klein** (z. B. Komoren: 1 Tatverdächtiger bei 8 Personenjahren → Rate 12.500,00 je 100.000).
- Frage 2 („Was braucht eine Zahl, damit man sagen kann, sie sei ‚viel‘ oder ‚wenig‘?“): **Eine zweite Zahl, mit der man vergleicht.**
- Frage 3 („Welche Aussagen zum Konfidenzintervall stimmen?“): **Ein weites Intervall zeigt eine unsichere Schätzung** und **Überschneiden sich zwei Intervalle, ist die Richtung nicht sicher**.
- Frage 4 („Welche Rangfolge für Österreich gehört zu welcher Herangehensweise?“): **Nur zählen: Österreich auf Platz 1** und **Mit Nenner: Österreich auf Platz 99**.
- *Was sich geändert hat und was nicht:* Durch das Teilen durch die Personenjahre ändert sich die Rangfolge drastisch: Österreich fällt von Platz 1 (nach Anzahl) auf Platz 99 von 101 (nach Rate), und Kleinstgruppen mit einzelnen Fällen rücken an die Spitze oder fallen ohne Nenner ganz heraus. Nicht geändert haben sich die zugrunde liegende Zählung (angezeigte Tatverdächtige) sowie die drei fehlenden Einflussfaktoren (Anzeigeverhalten, Alters-/Geschlechtsstruktur, Staatsbürgerschaftsrecht), sodass auch Raten mit Intervallen keine Ursachen belegen.

Wer die Rohdaten sehen darf und warum die Kreuztabelle aus der Anfrage
stammt, behandelt die Parallel-Lektion
[SA-08 — Wer darf die Daten sehen?](../SA-08-wer-darf-die-daten-sehen/lesson.html)
mit ihrer eigenen [Aufgabe](../SA-08-wer-darf-die-daten-sehen/aufgabe.md).

**4a) Starten und lesen.** Führe `runbook.R` aus. Notiere: Wie viele Zeilen
haben die Rohdaten, wie viele Fälle bleiben am Ende für jede der drei
Tafeln übrig — und welche Zeilen fallen unterwegs weg? Warum?

**Antwort 4a:**
- **Rohdaten:** `pks_morde-frauen_2019-2023_roh.csv` hat **793 Zeilen** (7 Spalten, 10 Abschnitte); `aoef_faelle_2019-2026_roh.csv` hat **200 Zeilen** (13 Spalten, Jahrgänge 2019–2026).
- **Verbleibende Fälle je Tafel & was wegfällt:**
  - **Tafel 1 (Herkunft × Delikt):** **406** Tatverdächtige (von `418` in `pks_person`). Wegfallen die übrigen 8 PKS-Abschnitte, alle Bundesland-, Geschlechts-, Altersklassen- und Gesamt-Summenzeilen in den zwei Täter-Abschnitten (verhindert Doppelzählungen) sowie **12** Tatverdächtige mit `gruppe == "ungeklärt"`.
  - **Tafel 2 (Bundesland × Jahr):** **187** Opfer vollendeter Morde an Frauen. Wegfallen die anderen 9 Abschnitte sowie die gedruckte Summenzeile `Österreich` im Abschnitt `mord_vollendet_opfer`, damit die Gesamtsumme nicht doppelt gezählt wird (von den 187 Fällen geht keiner verloren).
  - **Tafel 3 (Beziehung × Herkunft):** **87** AÖF-Fälle (von 200 Rohzeilen). Es fallen **113** Zeilen weg: einerseits 8 Sonderblock-Zeilen (Täterinnen, Zufallsopfer, „Weitere Mordfälle innerhalb der Familie“, die nicht zur Femizid-Hauptliste zählen), andererseits Fälle ohne bekannte Beziehung (`is.na(beziehung_kat)`: 9 Zeilen gesamt) und vor allem ohne bekannte Herkunftsangabe in den Medienberichten (`herkunft_gruppe == "ungeklärt"`: 106 Zeilen gesamt, davon 99 in den Hauptlisten).

**4b) Die Einrückung.** Öffne `R/01_einlesen.R` und entferne testweise
`trim_ws = FALSE`. Was passiert mit der Summenprobe in `R/02_tidy.R`?
Erkläre in zwei Sätzen, warum `str_count(zeile, "^\\s+")` ohne diese Option
immer 0 liefert.

**Antwort 4b:**
Die Summenprobe in `R/02_tidy.R` **besteht weiterhin** (alle 50 Abschnitt-Jahr-Kombinationen sowie die 10 Tatverdächtigen-Kombinationen stimmen), weil `02_tidy.R` die Ebenen bewusst nicht über die Einrückung, sondern über `str_squish(zeile)` und die bekannten Textlabels (`bundeslaender`, `summen_labels`) erkennt.
Ohne `trim_ws = FALSE` nutzt `readr::read_csv()` standardmäßig `trim_ws = TRUE` und schneidet beim Einlesen alle führenden und nachfolgenden Leerzeichen aus jedem Feld ab. Da danach keine Zeile von `zeile` mehr mit Leerraum beginnt, findet `str_count(zeile, "^\\s+")` keinen Treffer und liefert für jede der 793 Zeilen 0 (bzw. `str_extract()` nur `NA`).

**4c) Von Hand nachrechnen.** Nimm Tafel 1 (Herkunft × Delikt). Berechne die
erwartete Häufigkeit für die Zelle „Drittstaat / vollendet" von Hand und
vergleiche mit `chisq.test(...)$expected`. Der Test liefert
`X² = 13,678`, `df = 2`, `p = 0,0011`.

**Antwort 4c:**
Zeilensumme `Drittstaat` = `23 + 71 = 94`, Spaltensumme `vollendet` = `23 + 17 + 118 = 158`, Gesamtsumme = `406`.
Von Hand: `erwartet = (94 · 158) / 406 = 14.852 / 406 ≈ 36,5813`.
Vergleich mit `chisq.test(tafel_nation_delikt)$expected`: R liefert exakt `36.58128` (gegenüber `23` beobachteten Fällen).

**4d) Die 80-%-Regel auf drei Tafeln.** Prüfe für alle drei Tafeln den
Anteil der Zellen mit Erwartungswert < 5. Wo hält die Voraussetzung, wo
nicht? Was folgt daraus für das jeweilige Testverfahren — und warum ist
`fisher.test()` bei Tafel 3 die ehrlichere Wahl?

**Antwort 4d:**
- **Tafel 1 (Herkunft × Delikt, 3×2):** **0 von 6 = 0 %** unter 5 (Minimum `20,24`). Voraussetzung **erfüllt** → der reguläre `chisq.test()` ist verlässlich (`p = 0,0011`).
- **Tafel 2 (Bundesland × Jahr, 9×5):** **31 von 45 ≈ 68,9 %** unter 5 (nur 31,1 % ≥ 5). Voraussetzung **verletzt** → regulärer `chisq.test()` warnt; es ist ein simulierter p-Wert (`simulate.p.value = TRUE, B = 1e4` → `p = 0,4954`) oder `fisher.test()` nötig.
- **Tafel 3 (Beziehung × Herkunft, 3×3):** **4 von 9 ≈ 44,4 %** unter 5 (`2,18`, `1,15`, `4,15`, `2,18`; nur 55,6 % ≥ 5). Voraussetzung **verletzt** → `chisq.test()` (`p = 0,2582`) wäre eine ungenaue Näherung. `fisher.test()` (simuliert `p = 0,2447`) ist die ehrlichere Wahl, weil er bei kleinem Stichprobenumfang (`n = 87`, beobachtete Zellen bis hinunter zu 2 und 3) keine asymptotische Normal-/Chi-Quadrat-Näherung voraussetzt, sondern exakt auf Basis der festen Randsummen testet.

**4e) Der Anpassungstest.** Vergleiche die Herkunftsverteilung der
Tatverdächtigen mit den Bevölkerungsanteilen. Formuliere das Ergebnis in
einem Satz — und dann in einem zweiten Satz, was der Test **nicht** sagt.
Denke an Anzeigequote, Aufklärungsquote und daran, wer überhaupt in der
Polizeilichen Kriminalstatistik landet.

**Antwort 4e:**
- *Ergebnis (`X² = 199,12`, `df = 2`, `p < 2,2e-16`; beobachtet `260 / 52 / 94` vs. erwartet `348,75 / 29,64 / 27,61`):* Die Herkunftsverteilung der erfassten Tatverdächtigen weicht statistisch hochsignifikant (`p < 0,001`) von den Bevölkerungsanteilen (85,9 % / 7,3 % / 6,8 %) ab.
- *Was der Test nicht sagt:* Er nennt weder Ursachen für diese Abweichung noch bildet er das tatsächliche Verhalten von Bevölkerungsgruppen ab, weil in der PKS nur **angezeigte und aufgeklärte** Tatverdächtige (abhängig von Anzeigequote, Aufklärungsquote und Dunkelfeld) landen und Faktoren wie Alters- und Geschlechtsstruktur oder Mehrfachzählungen derselben Person über Jahre nicht herausgerechnet sind.

**4f) Cramér's V.** Berechne für alle drei Tafeln Cramér's V. Ordne die
Werte ein: Was heißt „signifikant, aber schwach"? Warum kann ein Test bei
n = 187 signifikant sein, ohne dass der Zusammenhang praktisch bedeutsam
ist?

**Antwort 4f:**
- **Werte:** Tafel 1: **V = 0,184** (`p = 0,0011`), Tafel 2: **V = 0,206** (`p = 0,4797`, simuliert `0,4954`), Tafel 3: **V = 0,174** (`p = 0,2582`, Fisher `0,2447`).
- **Einordnung:** Alle drei Werte liegen nahe bei 0 (etwa `0,17–0,21` auf einer Skala von 0 bis 1) und zeigen jeweils nur einen **schwachen** Zusammenhang. „Signifikant, aber schwach“ (wie bei Tafel 1) heißt, dass der Zusammenhang bei `n = 406` statistisch nicht mehr gut als Zufall erklärbar ist, inhaltlich aber nur einen kleinen Teil der Unterschiede erklärt.
- **Einfluss von n:** Da `X² = n · min(r − 1, c − 1) · V²` direkt mit `n` wächst, kann bei ausreichend großem `n` (z. B. `n = 187` bei wenigen Freiheitsgraden) selbst ein kleiner Effekt (`V` niedrig) statistisch signifikant werden, ohne praktisch bedeutsam zu sein. (In Tafel 2 mit `n = 187` reicht `V = 0,206` wegen der großen Tabelle mit `df = 32` allerdings nicht einmal für Signifikanz.)

**4g) Operationalisierung.** Für 2023 nennt die PKS 42 getötete Frauen, der
AÖF 26 Femizide, und das BMI schreibt, „Femizid" sei dem Strafgesetzbuch
fremd. Alle drei haben recht. Erkläre in fünf Sätzen, warum — und was das
für jede Tabelle bedeutet, die man aus diesen Zahlen baut.

**Antwort 4g:**
Alle drei Aussagen stimmen, weil jede Stelle etwas anderes definiert und misst. Die PKS zählt für 2023 alle **42** vollendeten Tötungen weiblicher Opfer nach dem geschlechtsneutralen Tatbestand Mord (§ 75 StGB), unabhängig von Motiv oder Täter-Opfer-Beziehung. Der AÖF zählt anhand von Medienberichten **26** mutmaßliche Femizide (25 Zeilen inklusive Doppelnummer `11/12` in der Hauptliste), also nur Fälle, die seiner engeren Definition geschlechtsbezogener Tötungen im Naheverhältnis entsprechen. Das BMI weist zurecht darauf hin, dass „Femizid“ im österreichischen Strafgesetzbuch kein eigener Straftatbestand ist und von der Kriminalpolizei daher auch nicht gesondert gezählt werden kann. Für jede Auswertung bedeutet das, dass Zahlen immer an ihre Operationalisierung und Datenquelle gebunden sind und nur unter Angabe von Definition, Zeitraum und Erhebungsart verglichen werden dürfen.

> **Hinweis zur Sprache:** In den Daten stehen Fälle und Tatverdächtige,
> keine „Täter" und keine Nationalitäten als Eigenschaft von Menschen. Die
> Studie, aus der die Vergleichszahlen stammen, warnt ausdrücklich davor,
> aus der Nationalität eine Risikogruppe zu konstruieren.

**4h) Die Originaldokumente.** Lies in den echten Parlamentsdokumenten nach —
sie sind öffentlich, und dieses Projekt existiert nur, weil sie es sind:

- **Anfrage [18374/J](https://www.parlament.gv.at/gegenstand/XXVII/J/18374)**
  (Rosa Ecker, FPÖ, April 2024) und ihre
  **Beantwortung [17838/AB](https://www.parlament.gv.at/gegenstand/XXVII/AB/17838)**
  mit der [30-seitigen Beilage](https://www.parlament.gv.at/dokument/XXVII/AB/17838/imfname_1636158.pdf)
  — unsere PKS-Rohdaten. Finde im Antworttext den Satz, in dem das BMI
  erklärt, warum es „Femizid" nicht zählt, und zitiere ihn wörtlich.
- **Anfrage [5526/J](https://www.parlament.gv.at/gegenstand/XXVIII/J/5526)**
  (Christian Lausch, FPÖ, März 2026, Titel: „Syrer (19) soll 16-Jährige
  vergewaltigt haben") und ihre
  **Beantwortung [4981/AB](https://www.parlament.gv.at/gegenstand/XXVIII/AB/4981)**
  mit der [Beilage](https://www.parlament.gv.at/dokument/XXVIII/AB/4981/imfname_1761167.pdf):
  Tatverdächtige nach § 201 StGB (Vergewaltigung) je Nationalität,
  2020–2025. Vergleiche: Wie reagiert der Minister auf eine Einzelfall-
  Schlagzeile — mit dem Fall oder mit einer Jahresreihe?
- Die **[AÖF-Zählung](https://www.aoef.at/index.php/zahlen-und-daten/femizide-in-oesterreich)**
  mit den [Jahreslisten als PDF](https://www.aoef.at/images/04a_zahlen-und-daten/Frauenmorde-2022_Liste-AOEF.pdf)
  und der zweiten Zählung „Fälle schwerer Gewalt".

Aufgabe dazu (zwei Sätze je Dokument): Wer fragt — und was will die Frage
erreichen? Was antwortet das Dokument — Zahlen, oder eine Absage in Zahlen?
Schließlich: Welche der drei Quellen (PKS-Beilage, § 201-Beilage, AÖF-Liste)
würdest du für welche Fragestellung einsetzen — und welche Zahl kann
keine von ihnen liefern?

**Antwort 4h:**
- **Wörtliches BMI-Zitat aus 17838/AB:**
  > „Der Begriff ‚Femizid' ist dem Strafgesetzbuch fremd, weswegen eine objektivierbare und für die Kriminalpolizei anwendbare Definition in diesem Kontext gar nicht möglich ist."
- **Reaktion in 4981/AB auf die Einzelfall-Schlagzeile (5526/J):**
  Der Minister reagiert **nicht** auf den Einzelfall, sondern deeskalierend mit einer sechsjährigen **Jahresreihe / Vollerhebung (2020–2025)** zu § 201 StGB über alle 103 Nationalitätenzeilen, aus der auch hervorgeht, dass österreichische Tatverdächtige weiterhin die Mehrheit stellen (z. B. 609 von 1.147 im Jahr 2025).
- **Einordnung (zwei Sätze je Dokument):**
  1. **18374/J → 17838/AB (PKS-Beilage):** Abgeordnete Rosa Ecker (FPÖ) fragt nach der „Herkunft der Täter von Frauenmorden“ (2019–2023) und ordnet Gewalt vorab im Migrationskontext ein, um statistische Belege dafür zu erhalten. Das BMI liefert zwar die 30-seitige disaggregierte PKS-Beilage in Zahlen, erteilt dem Begriff „Femizid“ mangels Strafgesetzbuch-Tatbestand aber eine Absage und weist auf die fehlende amtliche Femizid-Kategorie hin.
  2. **5526/J → 4981/AB (§ 201-Beilage):** Abgeordneter Christian Lausch (FPÖ) u. a. stellt einen einzelnen Pressebericht („Syrer (19) soll 16-Jährige vergewaltigt haben“) an den Anfang, um politische Kritik an Asyl- und Migrationspolitik zu stützen. Das BMI antwortet nicht zum Einzelfall, sondern liefert sachlich vollständige Jahresreihen (2020–2025) nach Nationalität, Asylwerberstatus und Beziehungstyp sowie bei Dunkelfeld-Fragen eine Absage mangels eigener Erhebung.
  3. **AÖF-Zählung (Femizid-Listen & „Fälle schwerer Gewalt“):** Der Verein Autonome Österreichische Frauenhäuser (AÖF) erhebt selbst laufend Fälle aus Medienberichten, um geschlechtsspezifische Gewalt gegen Frauen sichtbar zu machen und Lücken im Gewaltschutz aufzuzeigen. Die Listen liefern detaillierte Fallzahlen inklusive Tatbeziehung und „Fällen schwerer Gewalt“, bleiben aber ohne PKS-Zugang bei Merkmalen wie der Herkunft häufig lückenhaft (`k.A.`).
- **Einsatz der drei Quellen & gemeinsame Lücke:**
  - **PKS-Beilage (17838/AB):** für amtliche Opfer- und Tatverdächtigenzahlen bei Mord (§ 75 StGB) an Frauen 2019–2023 nach Bundesland, Alter, Nationalität und Aufklärungsstatus.
  - **§ 201-Beilage (4981/AB):** für mehrjährige amtliche Tatverdächtigen-Zeitreihen (2020–2025) zu Vergewaltigungen je Nationalität und Asylwerberstatus.
  - **AÖF-Liste:** für Analysen zum Beziehungs- und Hergangskontext bei mutmaßlichen Femiziden und Fällen schwerer Gewalt bis in die Gegenwart (2024–2026).
  - **Welche Zahl keine von ihnen liefern kann:** Die wahre Gesamtzahl aller Taten inklusive des **Dunkelfelds** (nicht angezeigte und nicht medial berichtete Fälle), die Zahl rechtskräftiger Verurteilungen mit dem Motiv „Femizid“ sowie nach Alter, Geschlecht und Anzeigeverhalten bereinigte Kausalraten.
