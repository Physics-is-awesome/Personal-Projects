"""Assembly generation: assembled, exploded and sectioned models; STEP/STL export."""
import os
import cadquery as cq
import params as P
import registry as R

OUT = os.path.join(os.path.dirname(__file__), "out")


def _color(name):
    r, g, b = R.COLORS[R.BY_NAME[name]["color"]]
    return cq.Color(r, g, b)


def build_assembly(exploded=False):
    asm = cq.Assembly(name="hall_thruster_exploded" if exploded else "hall_thruster")
    shapes = R.assembled_shapes()
    for r in R.REG:
        dz = r["explode"] if exploded else 0
        for i, s in enumerate(shapes[r["name"]]):
            nm = r["name"] if len(shapes[r["name"]]) == 1 else f"{r['name']}_{i+1}"
            asm.add(s.translate((0, 0, dz)) if dz else s, name=nm, color=_color(r["name"]))
    return asm


def section_shapes(plane_y=0.0):
    """Longitudinal section: keep material with y >= plane_y (cut face looks toward -Y)."""
    shapes = R.assembled_shapes()
    keep = cq.Workplane("XY").box(400, 200, 400, centered=(True, False, True)).translate((0, plane_y, 0))
    out = {}
    for name, lst in shapes.items():
        out[name] = [s.intersect(keep) for s in lst]
    return out


def export_all():
    for d in ("step", "stl", "images"):
        os.makedirs(os.path.join(OUT, d), exist_ok=True)
    shapes = R.assembled_shapes()
    # per-part files in PRINT orientation
    from orient import print_oriented
    for r in R.REG:
        s = print_oriented(r["name"], shapes[r["name"]][0])
        cq.exporters.export(s, os.path.join(OUT, "step", f"{r['name']}.step"))
        cq.exporters.export(s, os.path.join(OUT, "stl", f"{r['name']}.stl"),
                            tolerance=0.02, angularTolerance=0.1)
    # assembled / exploded STEP (coloured) + section STL
    build_assembly(False).save(os.path.join(OUT, "step", "hall_thruster_assembly.step"))
    build_assembly(True).save(os.path.join(OUT, "step", "hall_thruster_exploded.step"))
    sec = section_shapes()
    comp = cq.Compound.makeCompound([s.val() for lst in sec.values() for s in lst])
    cq.exporters.export(cq.Workplane().add(comp), os.path.join(OUT, "step", "hall_thruster_section.step"))


if __name__ == "__main__":
    export_all()
    print("exported ->", OUT)
