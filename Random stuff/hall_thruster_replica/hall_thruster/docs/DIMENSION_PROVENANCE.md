# Dimension provenance

D = documented in a published source (full-scale value; the model multiplies by the scale factor). E = estimated by the designer, NOT documented. P = modified for printing / assembly.

| Item | Value | Tag | Source / note |
|---|---|---|---|
| Channel outer diameter (full scale) | 100 mm | D | Goebel & Katz (JPL) ch.7; NASA CR-195379; arXiv:1805.06120 centreline+width |
| Channel inner diameter (full scale) | 70 mm | D (conflict) | Goebel & Katz: 7 cm; Hofer/Reid (85 mm centreline, 15 mm width). NASA CR-195379 says 5.6 cm - NOT used |
| Channel length (full scale) | 25 mm | D | Hofer 2007 / Reid & Gallimore 2007 via arXiv:1805.06120 Table 1 |
| Cathode exit ~1 cm downstream of thruster exit (full scale) | 10 mm | D | NASA CR-195379 (as read; see caveat below) |
| Architecture: annular channel, inner+outer coils, poles, anode/gas distributor at channel base, external cathode | - | D | Goebel & Katz ch.7; Fakel/NASA SPT descriptions; patents US5892329, US9476413 |
| Model scale factor | 0.65 | P | chosen so the body fits the 100-120 mm target |
| Channel OD / ID / length (model) | 65.0 / 45.5 / 16.25 mm | D x scale |  |
| Cathode tip downstream of exit plane (model) | 6.5 mm | D x scale |  |
| Housing OD / mounting flange OD | 108 / 116 mm | E / P | SPT-100 outer envelope not found in sources |
| Rear cover depth | 34 mm | E | display envelope; real depth not found |
| Pole-face setback behind exit plane | 2.0 mm | E |  |
| Core / bobbin / coil radii, coil height | core R10.0, coils R11.3-19.2 and R35.4-42.0 | E | two coils only (real SPT-100 uses more outer coils) |
| Channel wall thickness / backplate thickness | 1.2 / 1.0 mm | P | printable minimum; real ceramic walls differ |
| Anode: 24 holes dia 0.8, ring 1.2 mm | - | E | representative; real distributor geometry not documented in sources found |
| Cathode: base radius, tilt, body dia | R65.0, 12.0 deg, 9.2 mm | E | tilt and size are estimates |
| Wall thickness | 1.2-1.6 mm | P | user brief |
| Sliding / press clearances | 0.15 / 0.05 mm | P | tune for your printer |

## Caveats

- Sources disagree on the SPT-100 inner channel diameter (70 mm vs 56 mm). The 100/70 pair is used because it matches the 85 mm centreline + 15 mm width figures.
- Only channel OD/ID/length and cathode offset were found in the sources I could open. Overall thruster envelope, pole/coil dimensions, anode geometry and cathode size were NOT found; they are estimates (E).
- Two coils (one inner, one outer) are modelled. Real SPT-100 hardware generally uses several outer coils, so this is a simplification.
- The cathode offset figure came from a fetched NASA report page that gave a one-line statement; verify against the original before relying on it.
- This is a display replica; none of the electrical or magnetic behaviour is represented.
