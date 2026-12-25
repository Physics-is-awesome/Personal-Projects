# Printable Hall-effect thruster replica (SPT-100 architecture)

A 116 mm display model: annular ceramic discharge channel, brass anode and gas manifold, inner and outer
coils with pole pieces and return yoke, external tilted cathode, removable rear cover and front housing.
Body 108 mm, flange 116 mm, length 64 mm; 130 mm wide including the cathode.
It is a visual model only, not an operational thruster.

## Run
```
pip install cadquery trimesh numpy vtk
python assemble.py     # STEP + STL per part, assembled / exploded / section STEP
python validate.py     # validity, interference, clearances, build volume, overhangs, install path
python estimate.py     # filament + time estimates
python render.py       # PNG renders
python gen_docs.py     # regenerates docs/
```

## Layout
- `params.py` - every dimension, tagged documented [D] / estimated [E] / print [P]
- `parts/` - one module per subsystem (housing, magnetics, discharge, cathode, hardware)
- `registry.py` - names, colours, print notes, exploded offsets; `orient.py` print orientations
- `assemble.py`, `validate.py`, `estimate.py`, `render.py`, `gen_docs.py`
- `out/step`, `out/stl` (print orientation), `out/images`; `docs/`

Change a size in `params.py` and re-run the scripts; parts derive from it.
