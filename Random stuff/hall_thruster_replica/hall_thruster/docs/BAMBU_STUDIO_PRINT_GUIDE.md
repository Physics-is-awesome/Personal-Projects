# Bambu Studio print recommendations

Global profile for every part: **0.20 mm Standard**, 0.4 mm nozzle, PLA / PLA+ (Bambu PLA Basic or Matte), gyroid infill, supports OFF, wall generator Arachne, seam position aligned/back, no ironing. Brim: 5 mm outer brim on `rear_cover`, `front_housing`, `yoke_core`, `outer_magnetic` (large thin-walled rings).

The largest part is 116 x 116 mm, so every part fits any Bambu printer bed (including A1 mini). No supports are planned: the steepest overhang is the 45 deg flange chamfer (a few mm2 of facets sit right at the limit, see the validation report) and the widest bridge is about 7-10 mm.

| Part | Orientation on bed | Walls | Top / bottom layers | Infill (gyroid) | Supports | Notes |
|---|---|---|---|---|---|---|
| `rear_cover` x1 | End cap on the bed | 4 | 4 / 4 | 10% | none | PLA+ dark gray |
| `front_housing` x1 | Print upside-down: bezel lip on bed, open end with chamfered flange up | 4 | 4 / 5 | 10% | none | PLA+ dark gray |
| `yoke_core` x1 | Plate on bed, core tube vertical | 3 | 4 / 4 | 12% | none | PLA silk/metal gray |
| `manifold` x1 | Flip so stub points up; 7 mm groove bridges at the first layers (bridge-speed ok) | 3 | 3 / 3 | 15% | none | PLA metal gray |
| `inner_bobbin` x1 | Flange on bed, tube up | 3 | 3 / 3 | 15% | none | PLA dark gray |
| `outer_bobbin` x1 | Flange on bed, tube up | 3 | 3 / 3 | 15% | none | PLA dark gray |
| `inner_coil` x1 | Flat ring; grooves are the winding turns | 3 | 3 / 3 | 10% | none | PLA copper/orange |
| `outer_coil` x1 | Flat ring; grooves are the winding turns | 3 | 3 / 3 | 10% | none | PLA copper/orange |
| `outer_magnetic` x1 | Flip: pole flange on bed, tube up | 3 | 4 / 4 | 12% | none | PLA silk/metal gray |
| `inner_pole` x1 | Front face on bed, boss up | 3 | 4 / 4 | 15% | none | PLA silk/metal gray |
| `discharge_channel` x1 | Backplate on bed; walls vertical | 3 | 3 / 3 | 15% | none | PLA matte light gray |
| `anode` x1 | 1.2 mm ring; print solid | 3 | 3 / 3 | 100% | none | PLA brass/gold |
| `cathode_body` x1 | Tilted in assembly; print re-oriented (see print orientation) with nose up | 3 | 3 / 3 | 15% | none | PLA metal gray |
| `cathode_bracket` x1 | Foot plate on bed; collar leans 12 deg from vertical (overhang well under 45 deg) | 4 | 4 / 4 | 20% | none | PLA dark gray |
| `alignment_pin` x2 | Print 2-4; solid | 3 | 3 / 3 | 100% | none | PLA metal gray |

## Per-part notes

- **rear_cover** - End cap on the bed. Flange chamfer is 45 deg. Brim 5 mm optional.
- **front_housing** - Print upside-down: bezel lip on bed, open end with chamfered flange up.
- **yoke_core** - Plate on bed, core tube vertical.
- **manifold** - Flip so stub points up; 7 mm groove bridges at the first layers (bridge-speed ok).
- **inner_bobbin** - Flange on bed, tube up.
- **outer_bobbin** - Flange on bed, tube up.
- **inner_coil** - Flat ring; grooves are the winding turns.
- **outer_coil** - Flat ring; grooves are the winding turns.
- **outer_magnetic** - Flip: pole flange on bed, tube up.
- **inner_pole** - Front face on bed, boss up.
- **discharge_channel** - Backplate on bed; walls vertical.
- **anode** - 1.2 mm ring; print solid.
- **cathode_body** - Tilted in assembly; print re-oriented (see print orientation) with nose up.
- **cathode_bracket** - Foot plate on bed; collar leans 12 deg from vertical (overhang well under 45 deg).
- **alignment_pin** - Print 2-4; solid.

## Settings that matter

- Thin 1.2 mm ceramic walls (`discharge_channel`) print as 3 perimeters; keep outer wall speed at or below 120 mm/s and cooling at 100% for crisp rims.
- Fit-critical features (pole boss, core tube, anode ring, cathode collar): print one test piece first and, if tight, raise `CLR_PRESS` / `CLR` in `params.py` and regenerate.
- Holes are modelled at nominal size: enable Bambu Studio 'Precise wall' and, if screws bind, scale holes by +0.1 mm or re-ream.
- Multi-colour: each part is a single colour, so no AMS purge waste. Suggested: dark gray structure, silk/metal gray magnetic parts, copper coils, matte light gray ceramic, brass/gold anode.

## Estimated filament and print time

Estimates come from a volume/area model (not a slicer): shell + gyroid infill, +3% waste; time uses an effective extrusion rate of 7 / 9 / 12 mm3/s plus 4 s per layer. Re-check in Bambu Studio; expect about +/-25%.

| Part | Qty | Colour | Volume (cm3) | Filament (cm3) | Mass (g) | Layers | Time nominal | Time range |
|---|---|---|---|---|---|---|---|---|
| rear_cover | 1 | dark gray | 46.5 | 47.9 | 59.5 | 170 | 1 h 40 min | 1 h 18 min - 2 h 05 min |
| front_housing | 1 | dark gray | 21.7 | 22.4 | 27.7 | 115 | 0 h 49 min | 0 h 39 min - 1 h 01 min |
| yoke_core | 1 | metal gray | 17.4 | 16.7 | 20.8 | 94 | 0 h 37 min | 0 h 30 min - 0 h 46 min |
| manifold | 1 | metal gray | 3.2 | 3.3 | 4.0 | 29 | 0 h 08 min | 0 h 06 min - 0 h 10 min |
| inner_bobbin | 1 | dark gray | 2.1 | 2.2 | 2.7 | 84 | 0 h 10 min | 0 h 09 min - 0 h 11 min |
| outer_bobbin | 1 | dark gray | 6.3 | 6.5 | 8.0 | 84 | 0 h 18 min | 0 h 15 min - 0 h 21 min |
| inner_coil | 1 | copper | 11.6 | 6.1 | 7.5 | 79 | 0 h 17 min | 0 h 14 min - 0 h 20 min |
| outer_coil | 1 | copper | 24.6 | 14.4 | 17.9 | 79 | 0 h 32 min | 0 h 25 min - 0 h 40 min |
| outer_magnetic | 1 | metal gray | 19.7 | 20.3 | 25.1 | 106 | 0 h 45 min | 0 h 35 min - 0 h 55 min |
| inner_pole | 1 | metal gray | 3.2 | 3.2 | 4.0 | 22 | 0 h 07 min | 0 h 06 min - 0 h 09 min |
| discharge_channel | 1 | light gray | 9.4 | 9.6 | 12.0 | 92 | 0 h 24 min | 0 h 20 min - 0 h 29 min |
| anode | 1 | brass | 1.9 | 2.0 | 2.5 | 6 | 0 h 04 min | 0 h 03 min - 0 h 05 min |
| cathode_body | 1 | metal gray | 0.9 | 1.0 | 1.2 | 129 | 0 h 10 min | 0 h 10 min - 0 h 11 min |
| cathode_bracket | 1 | dark gray | 1.3 | 1.4 | 1.7 | 77 | 0 h 08 min | 0 h 07 min - 0 h 08 min |
| alignment_pin | 2 | metal gray | 0.0 | 0.0 | 0.0 | 25 | 0 h 02 min | 0 h 02 min - 0 h 02 min |
| **Total** | | | | | **195** | | **6 h 12 min** | 4 h 59 min - 7 h 35 min |
