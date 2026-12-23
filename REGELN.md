# Regeln: Netzhautbefunde darstellen

Status: [geprüft] = an den bisherigen Zeichnungen getestet, Schwellen aus denselben Daten
        [ungetestet] = Vorschlag
        [Festlegung] = Konvention

## Koordinaten [Festlegung]
- Uhrzeit (0, 12], 12 oben, Sicht wie beim Untersucher
- Exzentrizität: 0 Zentrum, 90 Äquator, 120 Ora, 150 äußerer Rand
- SVG-Radien: 0 → 0, 90 → 95, 120 → 142, 150 → 190
- Zentrum (200,200); Papille OD (245,195), OS (155,195)
- from → to läuft im Uhrzeigersinn

## Grundsätze [Festlegung]
- Das LLM übersetzt Sprache in klinische Angaben, der Compiler macht die Geometrie
- Nicht Genanntes bleibt null
- Diktiertes hat Vorrang vor Vorgaben
- Vorgeschlagene Werte sichtbar markieren, korrigierbar machen
- Außengrenze der Ablatio liegt jenseits der Ora

## Ablatio (in dieser Reihenfolge)
Die Reihenfolge als Ganzes ist [ungetestet].

1. Grenzen: from, to
2. Makula: wie diktiert. Sonst "off", wenn der Sektor die temporale
   Horizontale enthält (OD 9 Uhr, OS 3 Uhr) UND >= 4,5 Uhrzeiten umfasst,
   sonst "on" [geprüft: 67/76]
3. Bis zur Papille, wenn: so diktiert ODER Makula off ODER > 5 Uhrzeiten
   [Schwelle geprüft: 61/76]. Die Fovea muss zum Makulastatus passen.
4. Sonst peripher: Kreis auf der Kugel durch from und to an der Ora,
   Zentrum in Sektormitte bei Exzentrizität 95
   [geprüft: 31 Fälle, Median IoU 0,89]
5. Ausnahmen: optionale Stützpunkte oder eigenes Muster

## Lincoff-4-Muster [ungetestet]
- Riss oben, flache periphere Rinne, bullöse Blase unten
- Objekte: detachment (Rinne + untere Ablatio), highBullousDetachment, tear

## Sternfalte (PVR) [ungetestet]
- Punktobjekt: clock, eccentricity, size
- Symbol: 7 gebogene dunkelblaue Strahlen um einen Punkt
- Bereich "von X bis Y Uhr": mehrere Symbole

## Hinweise an den Untersucher [ungetestet]
Nur warnen, nie selbst einen Befund einzeichnen.

| Ablatio | Primäres Foramen suchen |
|---|---|
| Lincoff 1: oben temporal oder nasal | höchstens 1,5 Uhrzeiten von der höchsten Grenze |
| Lincoff 2: total oder über 12 Uhr | bei 12 Uhr bzw. zwischen 11 und 1 Uhr |
| Lincoff 3: unten | auf der Seite der Papille, auf der die Ablatio höher reicht |
| Lincoff 4: unten bullös | oberhalb der Horizontalen |

## Offene Datenprüfung
- 67dc, 9ed4: Text "Makula off", gezeichnet anliegend
- ffaf: Außengrenze teils innerhalb der Ora
- c5e0, f68d: Uhrzeiten in Text und Zeichnung widersprechen sich

## Nächster Test
- Ganze Regelkette an neuen, bisher ungenutzten Zeichnungen
