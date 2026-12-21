# Partei im Wandel, Erklärungsfaktoren im Wandel?

**Einwanderungssorgen, ökonomische Lage und AfD-Neigung (2014–2023)**

R-Code, Abbildungen und Tabellen zu einer Forschungsarbeit mit dem Sozio-oekonomischen Panel (SOEP). Untersucht wird, ob sich der Zusammenhang zwischen Sorgen über Zuwanderung bzw. ökonomischer Deprivation und der AfD-Neigung im Zeitverlauf verändert hat.

## Methode

- **Daten:** SOEP-Core v40.1 (Teaching Edition), Erhebungsjahre 2014–2023
- **Sample:** 43.781 Beobachtungen von 12.973 wahlberechtigten Personen mit Parteineigung
- **Modelle:** Fixed-Effects- und Hybridmodelle (Within-Between), logistische Regression, Average Marginal Effects
- **Standardfehler:** geclustert nach Primary Sampling Unit (PSU)
- **Robustheitsprüfungen:** lineare Wahrscheinlichkeitsmodelle, alternative Operationalisierung der AfD-Neigung

## Skripte

| Skript | Inhalt | Ergebnisse in der Arbeit |
|---|---|---|
| `Data Cleaning.R` | Aufbereitung der SOEP-Daten, Analysesample | – |
| `Deskriptive Analysen.R` | Deskriptive Abbildungen und Tabellen | Abb. 2–4 und 7, Tab. 3–8 |
| `Inferenzstatistische Analysen.R` | Regressionsmodelle, Tests, Robustheitsprüfungen | Abb. 5–6, Tab. 1–2 und 9–13 |
| `Radikalisierung und elektoraler Erfolg AfD.R` | Einstufung und Wahlergebnisse der AfD (unabhängig von den SOEP-Skripten) | Abb. 1 |

Die Abbildungen liegen in `Abbildungen/`, die Tabellen in `Tabellen/`.

## Daten

Die SOEP-Daten sind **nicht enthalten**, weil sie nicht weitergegeben werden dürfen. Sie können für wissenschaftliche Zwecke beim [Forschungsdatenzentrum des SOEP](https://www.diw.de/soep) beantragt werden.

Die Wahlergebnisse für Abbildung 1 liegen in `Data/`. Die übrigen Dateien müssen ergänzt werden:

```
Data/
  ppathl.rds, pl.rds, pgen.rds, hgen.rds, hbrutto.rds, design.rds   (SOEP-Core, nicht enthalten)
  BTW2025.csv                      (enthalten: Bundestagswahl 2025, Bundeswahlleiterin)
  LTW_2026_Sachsen-Anhalt.csv      (enthalten: Landtagswahl 2026, Statistisches Landesamt Sachsen-Anhalt)
Geodaten/
  btw25_geometrie_wahlkreise_shp_geo.*   (nicht enthalten: Wahlkreise 2025, Bundeswahlleiterin)
```

## Ausführen

1. Den Projektordner als Working Directory setzen.
2. Pakete installieren (verwendet wurde R 4.5.2):

```r
install.packages(c(
  "tidyverse", "haven", "survey", "scales", "patchwork", "ggrepel", "ggh4x", "psych",
  "openxlsx", "fixest", "survival", "plm", "car", "marginaleffects", "stargazer",
  "sf", "geodata", "extrafont", "gtable"
))
```

3. Zuerst `Data Cleaning.R` ausführen, danach die beiden Analyseskripte in beliebiger Reihenfolge.

Die Skripte erzeugen außerdem einige Kontrolltabellen, die nicht Teil der Arbeit sind.
