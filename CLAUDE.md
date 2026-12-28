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

# Stand (28.12.2026)
Umgesetzt:
- Uhrzeit in add_...(): "12:30" oder 12.5, Bereich [1, 13), parse_clock()
- Exzentrizität in add_...(): 0 bis 150 oder NULL, check_eccentricity()
- fundus_from_list(): Liste aus dem LLM-JSON -> add_...(), "eye" ist Pflicht;
  JSON mit simplify = FALSE einlesen; noch nicht exportiert
- as_json(): Ausgabe nach älterem JSON-Schema, mit Geometrie
- Zeichenfunktionen sind intern, fundus_image() bleibt vorerst exportiert
- Lizenz MIT

Zwei JSON-Formate, nicht austauschbar:
- LLM-Eingabe: eye, findings, encircling_band, Uhrzeit "12:30"
- as_json(): eyeSide, objects, encirclingBand, Uhrzeit dezimal in (0, 12]

# Offene Schritte
1. Neuer LLM-Prompt für fundus_from_list() (prompt.R, role.R verlangen
   noch Geometrie)
2. Restliche Eingaben prüfen: size, nur ein Wert bei Riss und Rundforamen
3. DESCRIPTION: Autor, ungenutzte Imports, R >= 4.1 statt 4.4.1;
   .Rbuildignore: app.R, CLAUDE.md, REGELN.md, rsconnect
4. devtools::check()
5. REGELN.md: 'im JSON nur "12:30"' gilt nur für das LLM-JSON
6. bullous, verantwortlicher Riss, Lincoff 4
7. App auf die DSL umstellen; Klicks liefern noch Uhrzeiten unter 1
