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

# Stand (30.12.2026)
Umgesetzt:
- Uhrzeit in add_...(): "12:30" oder 12.5, Bereich [1, 13), parse_clock()
- Exzentrizität in add_...(): 0 bis 150 oder NULL, check_eccentricity()
- fundus_from_list(): Liste aus dem LLM-JSON -> add_...(), "eye" ist Pflicht;
  JSON mit simplify = FALSE einlesen; noch nicht exportiert
- Befunde: Ablatio (auch bullös), Hufeisenriss, Riesenriss, Rundforamen,
  Gitter, Laser, Kryo, Sternfalte, Cerclage
- Totale bullöse Ablatio: ein Befund, erst as_svg() teilt sie zum Zeichnen auf
  (split_total_bullous())
- as_json(): Ausgabe nach älterem JSON-Schema, mit Geometrie. Typen und Felder
  mit den 94 Trainingsdateien verglichen; bullöse Ablatio heißt dort
  highBullousDetachment, Riesenriss giantTear mit clock und extent
- Zeichenfunktionen sind intern, fundus_image() bleibt vorerst exportiert
- Lizenz MIT

Zwei JSON-Formate, nicht austauschbar:
- LLM-Eingabe: eye, findings, Typen wie encircling_band, giant_tear, star_fold,
  Uhrzeit "12:30"
- as_json(): eyeSide, objects, Typen wie encirclingBand (steht in objects),
  Uhrzeit dezimal in (0, 12]

# Offene Schritte
1. Neuer LLM-Prompt für fundus_from_list() (prompt.R, role.R verlangen
   noch Geometrie)
2. Verantwortlicher Riss, Lincoff 4
3. App auf die DSL umstellen; Klicks liefern noch Uhrzeiten unter 1
4. as_json() lässt starFold vorläufig bewusst weg, weil das Haskell-Programm
   den Typ noch nicht kennt. Sobald es ihn einliest: Filter in as_document()
   (fundus.R), den Test "as_json leaves out star folds for now" und den
   Hinweis in der Dokumentation von as_json() entfernen
