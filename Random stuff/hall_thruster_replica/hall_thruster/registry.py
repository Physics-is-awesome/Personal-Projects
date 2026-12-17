"""Part registry: single source of truth for names, colors, quantities, print orientation,
explode offsets and per-part Bambu Studio notes."""
import params as P
from parts import housing, magnetics, discharge, cathode, hardware

# colour name -> (r,g,b) 0..1 for renders / STEP colours
COLORS = {
    "dark_gray": (0.22, 0.23, 0.25),
    "metal_gray": (0.62, 0.64, 0.68),
    "copper": (0.80, 0.42, 0.16),
    "light_gray": (0.86, 0.86, 0.84),
    "brass": (0.85, 0.68, 0.22),
}

# flip: rotate 180 deg about X so the feature listed on the bed faces down
# explode: axial offset (mm) in the exploded view
REG = [
    dict(name="rear_cover", fn=housing.rear_cover, color="dark_gray", qty=1, flip=False, explode=-60,
         role="Removable rear housing", filament="PLA+ dark gray",
         walls=4, top=4, bottom=4, infill=10, support="none",
         note="End cap on the bed. Flange chamfer is 45 deg. Brim 5 mm optional."),
    dict(name="front_housing", fn=housing.front_housing, color="dark_gray", qty=1, flip=True, explode=40,
         role="Outer thruster housing + mounting flange + bezel", filament="PLA+ dark gray",
         walls=4, top=4, bottom=5, infill=10, support="none",
         note="Print upside-down: bezel lip on bed, open end with chamfered flange up."),
    dict(name="yoke_core", fn=magnetics.yoke_core, color="metal_gray", qty=1, flip=False, explode=-30,
         role="Magnetic return yoke (back plate) + hollow inner core", filament="PLA silk/metal gray",
         walls=3, top=4, bottom=4, infill=12, support="none",
         note="Plate on bed, core tube vertical."),
    dict(name="manifold", fn=discharge.manifold, color="metal_gray", qty=1, flip=True, explode=-15,
         role="Propellant distribution manifold (groove + feed stub)", filament="PLA metal gray",
         walls=3, top=3, bottom=3, infill=15, support="none",
         note="Flip so stub points up; 7 mm groove bridges at the first layers (bridge-speed ok)."),
    dict(name="inner_bobbin", fn=magnetics.inner_bobbin, color="dark_gray", qty=1, flip=False, explode=-5,
         role="Inner coil bobbin", filament="PLA dark gray",
         walls=3, top=3, bottom=3, infill=15, support="none", note="Flange on bed, tube up."),
    dict(name="outer_bobbin", fn=magnetics.outer_bobbin, color="dark_gray", qty=1, flip=False, explode=-5,
         role="Outer coil bobbin", filament="PLA dark gray",
         walls=3, top=3, bottom=3, infill=15, support="none", note="Flange on bed, tube up."),
    dict(name="inner_coil", fn=magnetics.inner_coil, color="copper", qty=1, flip=False, explode=15,
         role="Inner coil winding (visual)", filament="PLA copper/orange",
         walls=3, top=3, bottom=3, infill=10, support="none", note="Flat ring; grooves are the winding turns."),
    dict(name="outer_coil", fn=magnetics.outer_coil, color="copper", qty=1, flip=False, explode=15,
         role="Outer coil winding (visual)", filament="PLA copper/orange",
         walls=3, top=3, bottom=3, infill=10, support="none", note="Flat ring; grooves are the winding turns."),
    dict(name="outer_magnetic", fn=magnetics.outer_magnetic, color="metal_gray", qty=1, flip=True, explode=28,
         role="Outer magnetic pole + return tube", filament="PLA silk/metal gray",
         walls=3, top=4, bottom=4, infill=12, support="none", note="Flip: pole flange on bed, tube up."),
    dict(name="inner_pole", fn=magnetics.inner_pole, color="metal_gray", qty=1, flip=True, explode=55,
         role="Inner magnetic pole (press-fit into core)", filament="PLA silk/metal gray",
         walls=3, top=4, bottom=4, infill=15, support="none", note="Front face on bed, boss up."),
    dict(name="discharge_channel", fn=discharge.discharge_channel, color="light_gray", qty=1, flip=False, explode=45,
         role="Ceramic channel: inner wall + outer wall + backplate (combined)", filament="PLA matte light gray",
         walls=3, top=3, bottom=3, infill=15, support="none", note="Backplate on bed; walls vertical."),
    dict(name="anode", fn=discharge.anode, color="brass", qty=1, flip=False, explode=30,
         role="Anode ring with injection passages", filament="PLA brass/gold",
         walls=3, top=3, bottom=3, infill=100, support="none", note="1.2 mm ring; print solid."),
    dict(name="cathode_body", fn=cathode.cathode_body, color="metal_gray", qty=1, flip=False, explode=75,
         role="External cathode housing", filament="PLA metal gray",
         walls=3, top=3, bottom=3, infill=15, support="none",
         note="Tilted in assembly; print re-oriented (see print orientation) with nose up."),
    dict(name="cathode_bracket", fn=cathode.cathode_bracket, color="dark_gray", qty=1, flip=False, explode=62,
         role="Cathode mounting bracket", filament="PLA dark gray",
         walls=4, top=4, bottom=4, infill=20, support="none",
         note="Foot plate on bed; collar leans 12 deg from vertical (overhang well under 45 deg)."),
    dict(name="alignment_pin", fn=hardware.alignment_pin, color="metal_gray", qty=2, flip=False, explode=-45,
         role="Flange alignment pins", filament="PLA metal gray",
         walls=3, top=3, bottom=3, infill=100, support="none", note="Print 2-4; solid."),
]

BY_NAME = {r["name"]: r for r in REG}

# Placement of the part in the ASSEMBLED position (builders already output assembled coordinates
# except the alignment pins, which are placed at the flange interface).
def assembled_shapes():
    import math
    from parts.common import polar
    out = {}
    for r in REG:
        s = r["fn"]()
        if r["name"] == "alignment_pin":
            shapes = []
            for az in P.PIN_AZ:
                x, y = polar(P.FLANGE_HOLE_R, az)
                shapes.append(s.translate((x, y, 0)))
            out[r["name"]] = shapes
        else:
            out[r["name"]] = [s]
    return out
