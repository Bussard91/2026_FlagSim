# FlagSim

Shiny-App, die zeigt, wie viele Laborbefunde betroffen sind, wenn Flag-Grenzen
("erhöht" / "erniedrigt") gesetzt oder geändert werden – auf Wunsch nach Alter und
Geschlecht gestaffelt.

## Starten

Doppelklick auf **`FlagSim starten.bat`** oder in R:

```r
shiny::runApp("C:/Users/Startklar/OneDrive/Desktop/Vibe-Coding/FlagSim")
```

Benötigt R ≥ 4.4 mit den Paketen `shiny`, `bslib` und `DT`.

## Ablauf

1. **Daten** – CSV/TXT hochladen (Trennzeichen wird erkannt, Dezimalkomma geht).
   Spalten für Geschlecht, Alter (Jahre) und Messwert zuordnen und die
   Geschlechtscodes festlegen. Werte wie `<5` oder `>2000` werden übernommen
   (knapp unter/über der Grenze) oder ausgeschlossen.
2. **Szenarien** – je Szenario eine Regeltabelle:
   `Geschlecht (alle/M/W/U) | Alter von (≥) | Alter bis (<) | Untere Grenze | Obere Grenze`.
   Leere Felder = offen. Die Regeln werden von oben nach unten geprüft; es gilt
   die erste passende Regel. Doppelklick auf eine Zeile → bearbeiten,
   **Strg+Enter** speichert. Alle Szenarien lassen sich als CSV speichern und
   wieder laden.
3. **Ergebnisse** – Anzahl und Anteil erniedrigt/erhöht je Szenario, Wechselmatrix
   gegenüber dem Referenz-Szenario, Aufschlüsselung nach Geschlecht und
   Altersgruppe sowie die Grafik Messwert gegen Alter mit eingezeichneten Grenzen.
4. **Sensitivität** – Kollektiv wählen (Geschlecht, Altersbereich) und mit dem
   Schieberegler einen Grenzwert durchspielen. Der gewählte Wert lässt sich
   direkt ins aktive Szenario übernehmen.

Links in der Seitenleiste: Referenz-Szenario, ob der Grenzwert selbst schon
als auffällig gilt (≤ / ≥ statt < / >), logarithmische Skala.
Alle Grafiken lassen sich als PNG herunterladen.

## Aufbau

- `app.R` – Oberfläche und Server-Logik
- `R/import.R` – Einlesen, Trennzeichen erkennen, Werte und Codes aufbereiten
- `R/flagging.R` – Regeln, Einstufung, Ergebnistabellen, Sensitivitätskurve
- `R/plots.R` – Grafiken (Base R)
- `tests/test_core.R` – Tests der Kernlogik: `Rscript tests/test_core.R`
