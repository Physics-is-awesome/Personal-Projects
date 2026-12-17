"""Generates docs/*.md and BOM csv from params, registry, estimates and the validation report."""
import csv
import json
import os
import params as P
import registry as R
import estimate as E

HERE = os.path.dirname(__file__)
DOCS = os.path.join(HERE, "docs")
os.makedirs(DOCS, exist_ok=True)


def w(name, text):
    open(os.path.join(DOCS, name), "w").write(text)


def provenance():
    s = P.SCALE
    rows = [
        ("Channel outer diameter (full scale)", "100 mm", "D", "Goebel & Katz (JPL) ch.7; NASA CR-195379; arXiv:1805.06120 centreline+width"),
        ("Channel inner diameter (full scale)", "70 mm", "D (conflict)", "Goebel & Katz: 7 cm; Hofer/Reid (85 mm centreline, 15 mm width). NASA CR-195379 says 5.6 cm - NOT used"),
        ("Channel length (full scale)", "25 mm", "D", "Hofer 2007 / Reid & Gallimore 2007 via arXiv:1805.06120 Table 1"),
        ("Cathode exit ~1 cm downstream of thruster exit (full scale)", "10 mm", "D", "NASA CR-195379 (as read; see caveat below)"),
        ("Architecture: annular channel, inner+outer coils, poles, anode/gas distributor at channel base, external cathode",
         "-", "D", "Goebel & Katz ch.7; Fakel/NASA SPT descriptions; patents US5892329, US9476413"),
        ("Model scale factor", f"{s}", "P", "chosen so the body fits the 100-120 mm target"),
        ("Channel OD / ID / length (model)", f"{2*P.R_CH_OUT:.1f} / {2*P.R_CH_IN:.1f} / {P.CH_LEN:.2f} mm", "D x scale", ""),
        ("Cathode tip downstream of exit plane (model)", f"{P.CATH_DOWNSTREAM:.1f} mm", "D x scale", ""),
        ("Housing OD / mounting flange OD", f"{2*P.HOUSING_RO:.0f} / {2*P.FLANGE_R:.0f} mm", "E / P", "SPT-100 outer envelope not found in sources"),
        ("Rear cover depth", f"{P.REAR_DEPTH:.0f} mm", "E", "display envelope; real depth not found"),
        ("Pole-face setback behind exit plane", f"{P.POLE_SETBACK:.1f} mm", "E", ""),
        ("Core / bobbin / coil radii, coil height", f"core R{P.CORE_RO}, coils R{P.IN_BOB_RO:.1f}-{P.IN_COIL_R1:.1f} and R{P.OUT_BOB_RO:.1f}-{P.OUT_COIL_R1:.1f}", "E", "two coils only (real SPT-100 uses more outer coils)"),
        ("Channel wall thickness / backplate thickness", f"{P.CH_WALL_T} / {P.BP_T} mm", "P", "printable minimum; real ceramic walls differ"),
        ("Anode: 24 holes dia 0.8, ring 1.2 mm", "-", "E", "representative; real distributor geometry not documented in sources found"),
        ("Cathode: base radius, tilt, body dia", f"R{P.CATH_BASE_R}, {P.CATH_TILT} deg, {2*P.CATH_RO:.1f} mm", "E", "tilt and size are estimates"),
        ("Wall thickness", f"{P.WALL_THIN}-{P.WALL_STD} mm", "P", "user brief"),
        ("Sliding / press clearances", f"{P.CLR} / {P.CLR_PRESS} mm", "P", "tune for your printer"),
    ]
    t = ["# Dimension provenance", "",
         "D = documented in a published source (full-scale value; the model multiplies by the scale factor). "
         "E = estimated by the designer, NOT documented. P = modified for printing / assembly.", "",
         "| Item | Value | Tag | Source / note |", "|---|---|---|---|"]
    t += [f"| {a} | {b} | {c} | {d} |" for a, b, c, d in rows]
    t += ["", "## Caveats", "",
          "- Sources disagree on the SPT-100 inner channel diameter (70 mm vs 56 mm). The 100/70 pair is used because it matches the 85 mm centreline + 15 mm width figures.",
          "- Only channel OD/ID/length and cathode offset were found in the sources I could open. Overall thruster envelope, pole/coil dimensions, anode geometry and cathode size were NOT found; they are estimates (E).",
          "- Two coils (one inner, one outer) are modelled. Real SPT-100 hardware generally uses several outer coils, so this is a simplification.",
          "- The cathode offset figure came from a fetched NASA report page that gave a one-line statement; verify against the original before relying on it.",
          "- This is a display replica; none of the electrical or magnetic behaviour is represented."]
    w("DIMENSION_PROVENANCE.md", "\n".join(t) + "\n")


def bom(rows, tot):
    hw = [("M3 x 6 mm screw (pan/button head)", 8, "6 join rear cover to front housing, 2 hold cathode bracket", "optional: M3 heat-set inserts (M3x5.7) in the 2.6 mm pilot holes"),
          ("M4 x 12 mm screw + nut", 4, "satellite-style mounting through the 4.5 mm holes", "optional, user supplied"),
          ("Gas feed tube (4 mm OD) or dummy", 1, "optional, push into rear fitting seat", "optional")]
    with open(os.path.join(DOCS, "BOM.csv"), "w", newline="") as f:
        cw = csv.writer(f)
        cw.writerow(["item", "qty", "type", "colour_or_note", "mass_g_each", "role"])
        for e in rows:
            r = R.BY_NAME[e["name"]]
            cw.writerow([e["name"], e["qty"], "printed", r["filament"], f"{e['mass_g']:.2f}", r["role"]])
        for h in hw:
            cw.writerow([h[0], h[1], "hardware", h[3], "", h[2]])
    t = ["# Bill of materials", "", "## Printed parts", "",
         "| # | Part | Qty | Filament | Est. mass each (g) | Role |", "|---|---|---|---|---|---|"]
    for i, e in enumerate(rows, 1):
        r = R.BY_NAME[e["name"]]
        t.append(f"| {i} | `{e['name']}` | {e['qty']} | {r['filament']} | {e['mass_g']:.1f} | {r['role']} |")
    t += ["", "## Hardware (not printed)", "", "| Item | Qty | Use | Note |", "|---|---|---|---|"]
    t += [f"| {a} | {b} | {c} | {d} |" for a, b, c, d in hw]
    t += ["", f"Printed total (estimate): **{tot['mass_g']:.0f} g** of PLA.", ""]
    t += ["Colour totals (estimate): " + ", ".join(
        f"{c.replace('_', ' ')} {sum(e['mass_g']*e['qty'] for e in rows if R.BY_NAME[e['name']]['color']==c):.0f} g"
        for c in R.COLORS)]
    w("BOM.md", "\n".join(t) + "\n")


def print_guide(rows, tot):
    t = ["# Bambu Studio print recommendations", "",
         "Global profile for every part: **0.20 mm Standard**, 0.4 mm nozzle, PLA / PLA+ (Bambu PLA Basic or Matte), "
         "gyroid infill, supports OFF, wall generator Arachne, seam position aligned/back, no ironing. "
         "Brim: 5 mm outer brim on `rear_cover`, `front_housing`, `yoke_core`, `outer_magnetic` (large thin-walled rings).",
         "",
         "The largest part is 116 x 116 mm, so every part fits any Bambu printer bed (including A1 mini). "
         "No supports are planned: the steepest overhang is the 45 deg flange chamfer (a few mm2 of facets sit right at the limit, see the validation report) and the widest bridge is about 7-10 mm.",
         "",
         "| Part | Orientation on bed | Walls | Top / bottom layers | Infill (gyroid) | Supports | Notes |",
         "|---|---|---|---|---|---|---|"]
    for e in rows:
        r = R.BY_NAME[e["name"]]
        t.append(f"| `{e['name']}` x{e['qty']} | {r['note'].split('. ')[0].rstrip('.')} | {r['walls']} | {r['top']} / {r['bottom']} | {r['infill']}% | {r['support']} | {r['filament']} |")
    t += ["", "## Per-part notes", ""]
    for r in R.REG:
        t.append(f"- **{r['name']}** - {r['note']}")
    t += ["", "## Settings that matter", "",
          "- Thin 1.2 mm ceramic walls (`discharge_channel`) print as 3 perimeters; keep outer wall speed at or below 120 mm/s and cooling at 100% for crisp rims.",
          "- Fit-critical features (pole boss, core tube, anode ring, cathode collar): print one test piece first and, if tight, raise `CLR_PRESS` / `CLR` in `params.py` and regenerate.",
          "- Holes are modelled at nominal size: enable Bambu Studio 'Precise wall' and, if screws bind, scale holes by +0.1 mm or re-ream.",
          "- Multi-colour: each part is a single colour, so no AMS purge waste. Suggested: dark gray structure, silk/metal gray magnetic parts, copper coils, matte light gray ceramic, brass/gold anode.",
          "", "## Estimated filament and print time", "",
          "Estimates come from a volume/area model (not a slicer): shell + gyroid infill, +3% waste; time uses an effective extrusion rate of 7 / 9 / 12 mm3/s plus 4 s per layer. Re-check in Bambu Studio; expect about +/-25%.", "",
          E.markdown(rows, tot)]
    w("BAMBU_STUDIO_PRINT_GUIDE.md", "\n".join(t) + "\n")
    with open(os.path.join(DOCS, "filament_and_time_estimates.csv"), "w", newline="") as f:
        cw = csv.writer(f)
        cw.writerow(["part", "qty", "volume_cm3", "filament_cm3", "mass_g_each", "layers", "time_nominal_min_each", "time_fast_min", "time_slow_min"])
        for e in rows:
            cw.writerow([e["name"], e["qty"], f"{e['volume_mm3']/1000:.2f}", f"{e['filament_mm3']/1000:.2f}",
                         f"{e['mass_g']:.2f}", e["layers"], f"{e['time_s']['nominal']/60:.1f}",
                         f"{e['time_s']['fast']/60:.1f}", f"{e['time_s']['slow']/60:.1f}"])


if __name__ == "__main__":
    rows, tot = E.run()
    provenance()
    bom(rows, tot)
    print_guide(rows, tot)
    import gen_docs2
    gen_docs2.write_all(rows, tot)
    print("docs written ->", DOCS)
