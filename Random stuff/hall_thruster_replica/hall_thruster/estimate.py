"""Filament and print-time ESTIMATES from the exported STL meshes (no slicer is available
in this workspace; values must be re-checked in Bambu Studio).

Model per part (print orientation):
  shell volume = lateral area * walls * 0.42 mm  +  top/bottom area * layers * 0.20 mm
  filament volume = min(V, shell + infill_fraction * (V - shell))
  mass = volume * 1.24 g/cm3 (PLA), +3 % for skirt/purge/flow error
  time = volume / Q_eff + layers * 4 s    with Q_eff 7 / 9 / 12 mm3/s  (slow / nominal / fast)
"""
import json
import os
import numpy as np
import trimesh
import registry as R

OUT = os.path.join(os.path.dirname(__file__), "out")
RHO = 1.24e-3        # g / mm3
LINE_W = 0.42
LAYER_H = 0.20
OVERHEAD = 1.03
Q = dict(slow=7.0, nominal=9.0, fast=12.0)
LAYER_S = 4.0


def part_estimate(r):
    m = trimesh.load(os.path.join(OUT, "stl", f"{r['name']}.stl"))
    V, area = float(m.volume), m.area_faces
    nz = m.face_normals[:, 2]
    lateral = float((area * (1 - np.abs(nz))).sum())
    top = float((area * np.clip(nz, 0, None)).sum())
    bot = float((area * np.clip(-nz, 0, None)).sum())
    shell = lateral * r["walls"] * LINE_W + top * r["top"] * LAYER_H + bot * r["bottom"] * LAYER_H
    shell = min(shell, V)
    fil = min(V, shell + (r["infill"] / 100.0) * (V - shell)) * OVERHEAD
    layers = int(round(m.bounds[1][2] / LAYER_H))
    t = {k: fil / q + layers * LAYER_S for k, q in Q.items()}
    return dict(name=r["name"], qty=r["qty"], volume_mm3=V, filament_mm3=fil, mass_g=fil * RHO,
                layers=layers, time_s=t, infill=r["infill"], walls=r["walls"],
                size=tuple(float(x) for x in m.extents))


def run():
    rows = [part_estimate(r) for r in R.REG]
    tot = dict(mass_g=0.0, **{f"time_{k}_h": 0.0 for k in Q})
    for e in rows:
        tot["mass_g"] += e["mass_g"] * e["qty"]
        for k in Q:
            tot[f"time_{k}_h"] += e["time_s"][k] * e["qty"] / 3600.0
    return rows, tot


def fmt_h(h):
    return f"{int(h)} h {int(round((h - int(h)) * 60)):02d} min"


def markdown(rows, tot):
    L = ["| Part | Qty | Colour | Volume (cm3) | Filament (cm3) | Mass (g) | Layers | Time nominal | Time range |",
         "|---|---|---|---|---|---|---|---|---|"]
    for e in rows:
        r = R.BY_NAME[e["name"]]
        tn = e["time_s"]["nominal"] / 3600
        lo, hi = e["time_s"]["fast"] / 3600, e["time_s"]["slow"] / 3600
        L.append(f"| {e['name']} | {e['qty']} | {r['color'].replace('_',' ')} | {e['volume_mm3']/1000:.1f} | "
                 f"{e['filament_mm3']/1000:.1f} | {e['mass_g']:.1f} | {e['layers']} | {fmt_h(tn)} | "
                 f"{fmt_h(lo)} - {fmt_h(hi)} |")
    L.append(f"| **Total** | | | | | **{tot['mass_g']:.0f}** | | **{fmt_h(tot['time_nominal_h'])}** | "
             f"{fmt_h(tot['time_fast_h'])} - {fmt_h(tot['time_slow_h'])} |")
    return "\n".join(L)


if __name__ == "__main__":
    rows, tot = run()
    print(markdown(rows, tot))
    json.dump(dict(parts=rows, total=tot), open(os.path.join(OUT, "estimates.json"), "w"), indent=1)
    by_color = {}
    for e in rows:
        c = R.BY_NAME[e["name"]]["color"]
        by_color[c] = by_color.get(c, 0) + e["mass_g"] * e["qty"]
    print("\nmass by colour (g):", {k: round(v, 1) for k, v in by_color.items()})
