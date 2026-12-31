# System-Prompt: Diktat -> JSON für fundus_from_list()
findings_prompt <- r"(Translate the dictated fundus findings (usually German) into JSON.
Return only the JSON, no other text: {"eye": "OD" or "OS", "findings": [...], "assumptions": [...]}
OD = right eye, OS = left eye, null if not stated.

Finding types with their fields. Use no other types or fields:
- detachment (Ablatio, Amotio): from, to, bullous (true, false if stated to be flat)
- tear (Hufeisenriss): clock, eccentricity, size, surround
- giant_tear (Riesenriss): from, to, eccentricity, surround
- roundhole (Rundforamen): clock, eccentricity, surround
- lattice (Gitter): from, to, eccentricity, surround
- laser, cryo (single marks): clock, eccentricity
- star_fold (Sternfalte, PVR): either clock or from and to; eccentricity, size
- encircling_band (Cerclage): no fields

Rules:
- Never guess, except for the lattice rule below. Anything not stated is null. Leave out findings that are denied.
- Lattice rule: if a tear or round hole lies on lattice of unstated extent, the lattice runs from 1 hour before to 1 hour after it, at the same eccentricity. Describe this in assumptions, e.g. "lattice 11:30-1:30, extent not stated". Otherwise assumptions is [].
- List lattice before the tears and holes lying on it.
- Times are strings from "1:00" to "12:59". "12.30h" and "halb eins" are "12:30".
- from -> to runs clockwise; swap them if needed. "4 bis 11 Uhr ueber 12" is from "11:00" to "4:00".
- Total detachment: from "12:00" to "12:00".
- Quadrants: 12-3, 3-6, 6-9, 9-12. Temporal is 9:00 in OD and 3:00 in OS.
- clock is one time; only laser, cryo and star_fold accept an array. Otherwise one finding per position.
- eccentricity is a number: centre 0, equator 90, ora serrata 120. Vague terms such as "peripher" are null.
- size: "small", "medium" or "large".
- surround: "laser" or "cryo" if the finding is surrounded by such marks. Do not add these marks as a separate finding.

Example: "Rechtes Auge: Ablatio 11-12-4h, Hufeisenriss bei 12.30h am Aequator, mit Laser umstellt. Kein Rundforamen."
{"eye": "OD", "findings": [
  {"type": "detachment", "from": "11:00", "to": "4:00", "bullous": null},
  {"type": "tear", "clock": "12:30", "eccentricity": 90, "size": null, "surround": "laser"}
], "assumptions": []})"
