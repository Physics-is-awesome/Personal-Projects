"""Geometry validation: solid validity, pairwise interference, clearances, build volume,
bounding envelope, overhang scan (on print-oriented STL meshes)."""
import itertools
import json
import os
import numpy as np
import trimesh
import params as P
import registry as R
from orient import print_oriented

# Pairs expected to touch (face contact) or be press-fit: interference volume must be ~0.
TOL_VOL = 0.5          # mm^3, boolean noise floor


def check_valid(shapes):
    rows = []
    for name, lst in shapes.items():
        for s in lst:
            v = s.val()
            rows.append((name, bool(v.isValid()), v.Volume(), len(v.Solids())))
    return rows


def check_interference(shapes):
    """Pairwise boolean intersection volume of the assembled parts."""
    items = [(n, s.val()) for n, lst in shapes.items() for s in lst]
    hits = []
    for (na, a), (nb, b) in itertools.combinations(items, 2):
        ba, bb = a.BoundingBox(), b.BoundingBox()
        if (ba.xmax < bb.xmin or bb.xmax < ba.xmin or ba.ymax < bb.ymin or bb.ymax < ba.ymin
                or ba.zmax < bb.zmin or bb.zmax < ba.zmin):
            continue
        try:
            v = a.intersect(b).Volume()
        except Exception as e:  # pragma: no cover
            v = float("nan")
        if v > TOL_VOL or v != v:
            hits.append((na, nb, v))
    return hits


def min_distance(a, b):
    from OCP.BRepExtrema import BRepExtrema_DistShapeShape
    d = BRepExtrema_DistShapeShape(a.wrapped, b.wrapped)
    d.Perform()
    return d.Value()


# (part A, part B, shift vector applied to A, required minimum gap in mm).
# Stacked parts touch face-to-face by design, so A is first lifted off the shared face by
# `shift`; the remaining distance is then the true radial / sliding clearance.
import math
_AX = (-math.sin(math.radians(P.CATH_TILT)), 0, math.cos(math.radians(P.CATH_TILT)))
CLEARANCE_PAIRS = [
    ("inner_pole", "discharge_channel", (0, 0, 0), 0.10),        # pole disc inside inner ceramic wall
    ("outer_magnetic", "discharge_channel", (0, 0, 0), 0.10),
    ("anode", "discharge_channel", (0, 0, 1.0), 0.10),           # anode between walls
    ("inner_bobbin", "yoke_core", (0, 0, 1.0), 0.05),            # bobbin slides on core
    ("inner_coil", "inner_bobbin", (0, 0, 1.0), 0.0),
    ("outer_magnetic", "front_housing", (0, 0, -1.0), 0.05),
    ("cathode_body", "cathode_bracket", tuple(1.0 * a for a in _AX), 0.05),
    ("cathode_body", "front_housing", (0, 0, 0), 1.0),
    ("manifold", "yoke_core", (0, 0, 1.0), 0.05),                # feed stub in yoke hole
    ("yoke_core", "outer_magnetic", (0, 0, 0), 0.05),
    ("outer_bobbin", "outer_magnetic", (0, 0, -1.0), 0.05),
    ("inner_bobbin", "inner_pole", (0, 0, -1.0), 0.0),
]


def check_clearances(shapes):
    rows = []
    for a, b, sh, need in CLEARANCE_PAIRS:
        d = min(min_distance(sa.translate(sh).val(), sb.val()) for sa in shapes[a] for sb in shapes[b])
        rows.append((a, b, d, need, d + 1e-9 >= need))
    return rows


def check_build_volume(shapes):
    rows = []
    for r in R.REG:
        s = print_oriented(r["name"], shapes[r["name"]][0])
        bb = s.val().BoundingBox()
        dims = (bb.xlen, bb.ylen, bb.zlen)
        rows.append((r["name"], dims, all(d <= 150.0 for d in dims)))
    return rows


def assembly_envelope(shapes):
    bbs = [s.val().BoundingBox() for lst in shapes.values() for s in lst]
    x0 = min(b.xmin for b in bbs); x1 = max(b.xmax for b in bbs)
    y0 = min(b.ymin for b in bbs); y1 = max(b.ymax for b in bbs)
    z0 = min(b.zmin for b in bbs); z1 = max(b.zmax for b in bbs)
    return (x1 - x0, y1 - y0, z1 - z0), (x0, x1, y0, y1, z0, z1)


def overhang_scan(stl_dir):
    """Fraction of surface area facing downward steeper than MAX_OVERHANG_DEG from vertical
    (i.e. needing support), excluding faces lying on the bed (z ~ 0)."""
    rows = []
    for r in R.REG:
        m = trimesh.load(os.path.join(stl_dir, f"{r['name']}.stl"))
        n = m.face_normals
        zc = m.triangles_center[:, 2]
        down = n[:, 2] < -np.cos(np.radians(P.MAX_OVERHANG_DEG)) * 1.01    # strictly steeper than 45 deg
        # downward facing but flat on the bed is fine
        on_bed = zc < 0.05
        bad = down & ~on_bed
        area = m.area_faces
        # Bridging faces: horizontal, small span - reported separately
        horiz = bad & (n[:, 2] < -0.99)
        slanted = bad & ~horiz
        rows.append((r["name"], area[horiz].sum(), area[slanted].sum(), m.area, m.is_watertight))
    return rows


def run():
    shapes = R.assembled_shapes()
    report = {}
    report["valid"] = check_valid(shapes)
    report["interference"] = check_interference(shapes)
    report["clearance"] = check_clearances(shapes)
    report["build"] = check_build_volume(shapes)
    env, ext = assembly_envelope(shapes)
    report["envelope"] = env
    report["extent"] = ext
    report["overhang"] = overhang_scan(os.path.join(os.path.dirname(__file__), "out", "stl"))
    return report


def print_report(rep):
    print("== SOLID VALIDITY ==")
    for n, ok, v, ns in rep["valid"]:
        print(f"  {n:18s} valid={ok} solids={ns} V={v:9.1f} mm3")
    print("== INTERFERENCE (pairs with overlap > %.1f mm3) ==" % TOL_VOL)
    print("  none" if not rep["interference"] else "")
    for a, b, v in rep["interference"]:
        print(f"  {a} x {b}: {v:.2f} mm3")
    print("== CLEARANCES ==")
    for a, b, d, need, ok in rep["clearance"]:
        print(f"  {a:15s} / {b:18s} gap={d:6.3f} need>={need:4.2f}  {'OK' if ok else 'FAIL'}")
    print("== BUILD VOLUME (print orientation, limit 150) ==")
    for n, dims, ok in rep["build"]:
        print(f"  {n:18s} {dims[0]:6.1f} x {dims[1]:6.1f} x {dims[2]:6.1f}  {'OK' if ok else 'FAIL'}")
    e = rep["envelope"]
    print(f"== ASSEMBLY ENVELOPE == X {e[0]:.1f}  Y {e[1]:.1f}  Z {e[2]:.1f} mm")
    print("== OVERHANG SCAN (downward-facing area not on bed; mm2) ==")
    for n, hz, sl, tot, wt in rep["overhang"]:
        print(f"  {n:18s} horizontal-bridge={hz:8.1f}  steep-slanted={sl:8.1f}  total={tot:9.1f}  watertight={wt}")


if __name__ == "__main__":
    print_report(run())


# ---------------------------------------------------------------- install-path sweep
# Intended assembly order (each part slides in along `axis` from outside the stack).
import math
_TILT_AX = (-math.sin(math.radians(P.CATH_TILT)), 0.0, math.cos(math.radians(P.CATH_TILT)))
ASSEMBLY_ORDER = [
    ("rear_cover", None),
    ("alignment_pin", (0, 0, 1)),
    ("yoke_core", (0, 0, 1)),
    ("manifold", (0, 0, 1)),
    ("inner_bobbin", (0, 0, 1)),
    ("outer_bobbin", (0, 0, 1)),
    ("inner_coil", (0, 0, 1)),
    ("outer_coil", (0, 0, 1)),
    ("outer_magnetic", (0, 0, 1)),
    ("discharge_channel", (0, 0, 1)),
    ("anode", (0, 0, 1)),
    ("inner_pole", (0, 0, 1)),
    ("front_housing", (0, 0, 1)),
    ("cathode_bracket", (0, 0, 1)),
    ("cathode_body", _TILT_AX),
]


def check_install_paths(shapes, travel=70.0, step=0.5):
    """Slide each part in from `travel` mm away; report the first collision with installed parts.
    Step (0.5) is below the thinnest wall (1.2) so thin walls cannot be jumped."""
    installed = []
    rows = []
    for name, axis in ASSEMBLY_ORDER:
        parts = shapes[name]
        if axis is None:
            installed += [(name, s.val()) for s in parts]
            rows.append((name, None, True))
            continue
        blocked_at = None
        for s in parts:
            vals = []
            d = travel
            while d > 1e-9:
                moved = s.translate(tuple(a * d for a in axis)).val()
                bm = moved.BoundingBox()
                for nm, o in installed:
                    bo = o.BoundingBox()
                    if (bm.xmax < bo.xmin or bo.xmax < bm.xmin or bm.ymax < bo.ymin or bo.ymax < bm.ymin
                            or bm.zmax < bo.zmin or bo.zmax < bm.zmin):
                        continue
                    if moved.intersect(o).Volume() > TOL_VOL:
                        blocked_at = (nm, d)
                        break
                if blocked_at:
                    break
                d -= step
            if blocked_at:
                break
        rows.append((name, blocked_at, blocked_at is None))
        installed += [(name, s.val()) for s in parts]
    return rows


if __name__ == "__main__":
    print("== INSTALL PATH SWEEP (each part slid in along its axis, 0.5 mm steps) ==")
    for n, blk, ok in check_install_paths(R.assembled_shapes()):
        print(f"  {n:18s} {'OK' if ok else 'BLOCKED by %s at %.1f mm out' % blk}")
