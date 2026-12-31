# Regeln: Netzhautbefunde darstellen

Status: [geprüft] = an den bisherigen Zeichnungen getestet, Schwellen aus denselben Daten
        [ungetestet] = Vorschlag
        [Festlegung] = Konvention

## Koordinaten [Festlegung]
- Uhrzeit [1, 13), 12 oben, Sicht wie beim Untersucher
- Eingabe als "12:30" oder 12.5, gespeichert als Dezimalzahl
- JSON vom LLM (fundus_from_list()): Uhrzeit nur als Text, "12:30"
- JSON aus as_json() (älteres Schema): Dezimalzahl in (0, 12], 12:30 Uhr = 0.5
- Exzentrizität: 0 Zentrum, 90 Äquator, 120 Ora, 150 äußerer Rand
- Uhrzeit und Exzentrizität bezeichnen bei Riss, Rundforamen, Laser und
  Kryo die Mitte
- SVG-Radien: 0 → 0, 90 → 95, 120 → 142, 150 → 190
- Zentrum (200,200); Papille OD (245,195), OS (155,195)
- from → to läuft im Uhrzeigersinn

## Grundsätze [Festlegung]
- Das LLM übersetzt Sprache in klinische Angaben, der Compiler macht die Geometrie
- Nicht Genanntes bleibt null
- Diktiertes hat Vorrang vor Vorgaben
- Vorgeschlagene Werte sichtbar markieren, korrigierbar machen
- Außengrenze der Ablatio liegt jenseits der Ora

## Ablatio [ungetestet]
Notwendige Parameter:
- from, to: Grenzen an der Ora. Gleiche Werte bedeuten eine totale Ablatio
  (12 Uhrzeiten) [Festlegung]

Optionale Parameter (nicht genannt = null):
- bullous: ja/nein
- Position des verantwortlichen Risses. Sie ändert die Grundform nicht,
  sondern wird für die Lincoff-Regeln gebraucht

Form:
1. Bis 3 Uhrzeiten Kreis, darüber Winkel. Bei temporalen Ablatios
   Kreis bis 4,5 Uhrzeiten. Temporal heißt: Sektormitte höchstens
   1 Uhrzeit von der temporalen Horizontalen (OD 9 Uhr, OS 3 Uhr) entfernt
2. Ausnahmen: optionale Stützpunkte oder eigenes Muster

- Kreis: auf der Kugel durch from und to an der Ora, Zentrum in Sektormitte
  bei Exzentrizität 95 (klinische Skala)
  [Kreis geprüft: 31 periphere Fälle, Median IoU 0,89]
- Winkel: von from zur Papille und weiter nach to. Beide Schenkel sind in der
  Mitte um 10 % ihrer Länge nach außen gewölbt, damit eine Ablatio bis zur
  temporalen Horizontalen die Makula einschließt
- Totale bullöse Ablatio: eine totale, nicht bullöse Ablatio und darüber vier
  bullöse Ablatios, eine je Quadrant (12-3, 3-6, 6-9 und 9-12 Uhr).
  Ausnahme von der Form: Winkel bis zur Papille, je Seite 0,5 Uhrzeiten
  schmaler als der Quadrant und um 5 % nach außen gewölbt, damit die vier
  Blasen konvex sind und sich nicht überlappen. Die Aufteilung gilt nur für die
  Zeichnung, im JSON bleibt es ein highBullousDetachment [Festlegung]

Der Makulastatus ist kein Parameter, er ergibt sich aus der Form.

Abgelöste Regeln (nur zum Vergleich):
- Makula "off", wenn der Sektor die temporale Horizontale enthält (OD 9 Uhr,
  OS 3 Uhr) und >= 4,5 Uhrzeiten umfasst: 67/76
- Bis zur Papille, wenn so diktiert, Makula off oder > 5 Uhrzeiten: 61/76

## Lincoff-4-Muster [ungetestet]
- Bedingung: Ablatio unten, bullous = ja, Riss oben
- Darstellung: bullöse Blase unten und anteriorer Anteil (flache periphere
  Rinne) vom Riss zur Blase
- Objekte: detachment (Rinne + untere Ablatio), highBullousDetachment, tear

## Riesenriss [ungetestet]
- Parameter: from, to (im Uhrzeigersinn), eccentricity (Mitte des Risses)
- Ab 3 Uhrzeiten. Kürzere werden gezeichnet, aber mit Warnung
- Symbol: rote Sichel mit blauem Rand entlang des Umfangs, in der Mitte
  16 SVG-Einheiten breit, an den Enden spitz

## Gitter ohne genannte Ausdehnung [ungetestet]
- Riss oder Rundforamen auf einem Gitter: Gitter je 1 Uhrzeit zu beiden
  Seiten, gleiche Exzentrizität, als Annahme gemeldet (assumptions)

## Umstellung [ungetestet]
- Angabe an Riss, Rundforamen, Gitter oder Riesenriss: surround = laser oder
  cryo
- Gitter: Herde ringsum, Abstand 17. Riesenriss: eine Reihe nur zentral,
  Abstand 20. Herde untereinander etwa alle 16 SVG-Einheiten
- Riss und Rundforamen: 8 Herde (L oder C) als Ring um den Befund
- Abstand in SVG-Einheiten: Riss klein 15, mittel 17, groß 24, Rundforamen 15
  (Median aus 65 einzeln liegenden Defekten der Trainingsdaten)
- Im JSON ein eigenes laser- oder cryo-Objekt [Festlegung]

## Sternfalte (PVR) [ungetestet]
- Punktobjekt: clock, eccentricity, size
- Symbol: 7 leicht gebogene dunkelgrüne Strahlen um einen Punkt
- Bereich "von X bis Y Uhr": mehrere Symbole, etwa eines je Uhrzeit,
  gleichmäßig verteilt, X und Y eingeschlossen (5 bis 8 Uhr: 4 Symbole)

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
