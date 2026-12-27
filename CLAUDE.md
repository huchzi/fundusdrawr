# Arbeitsweise
- Antworte auf Deutsch.
- Immer nur eine kleine Änderung pro Schritt, höchstens etwa 20 Zeilen.
- Erst erklären, was und warum, dann auf mein OK warten.
- Keine neuen Pakete und keine Umstrukturierung ohne Rückfrage.
- Code nur vorschlagen, ich setze ihn selbst ein und teste.
- Nicht selbst committen.

# Projekt
- Fachliche Regeln stehen in REGELN.md. Ungetestete Regeln sind markiert.
- Ziel: R-Paket (später evtl. CRAN), das Fundusbefunde als DSL beschreibt:
  fundus("OD") |> add_tear(clock = 1) |> as_svg()
- Beschreibung (fundus.R, findings.R) ist klinisch, Geometrie nur intern
- Die App (app.R) nutzt noch die alten Listen und wird später umgestellt
- inst/ vorerst ignorieren

# Offene Schritte
1. Eingaben in add_...() prüfen (clock, eccentricity)
2. fundus_from_list(): JSON vom LLM -> add_...(), ohne Geometrie im JSON
3. Zeichenfunktionen intern machen (@keywords internal statt @export)
4. DESCRIPTION bereinigen (Imports, Lizenz MIT, Autor, R >= 4.1)
5. devtools::check()
6. bullous, verantwortlicher Riss, Lincoff 4
7. App auf die DSL umstellen
