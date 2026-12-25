# Assembly instructions

Tools: 2 mm hex or Phillips driver for M3, flat file or 400-grit paper for fit adjustments.
Order below is the sequence that was validated by the install-path sweep in `validate.py`
(every part slides in along one axis without touching parts already placed).
Z is the thrust axis; "front" = exhaust side.

Preparation: remove brim marks, test-fit each press-fit feature, and lightly sand any elephant-foot on the
first layer of `yoke_core`, `outer_magnetic` and `discharge_channel`.

1. **Rear cover.** Stand `rear_cover` open end up (it rests on its end cap).
2. **Alignment pins.** Push the 2 `alignment_pin` into the two 3.1 mm flange holes marked by the pin pattern
   (azimuth 0 deg and 170 deg). About 2.5 mm of each pin stands proud of the flange face.
3. **Yoke and core.** Lower `yoke_core` into the cover so the plate sits on the internal ledge. Hollow core points up.
4. **Manifold.** Lower `manifold` onto the yoke; its 3 mm feed stub drops through the yoke hole into the socket on the
   gas feed tube. The stub only fits at one azimuth (azimuth 0, where the feed tube is).
5. **Inner coil.** Slide `inner_bobbin` over the core, then drop `inner_coil` over the bobbin tube.
6. **Outer coil.** Seat `outer_bobbin` on the yoke around the channel zone, then drop `outer_coil` over its tube.
7. **Outer magnetic circuit.** Lower `outer_magnetic` (pole flange + return tube) so the tube surrounds the yoke
   plate and the flange covers both coils.
8. **Discharge channel.** Lower `discharge_channel` onto the manifold. Its walls pass through the outer pole and
   around the inner coil zone. The backplate holes sit over the manifold groove.
9. **Anode.** Drop `anode` between the ceramic walls so its notch straddles the key rib on the outer wall
   (the rib is at azimuth 0). The 24 injection holes now line up with the backplate holes.
10. **Inner pole.** Press the boss of `inner_pole` into the core tube. It captures the inner coil.
11. **Front housing.** Lower `front_housing` over everything; the bezel lip must sit on the outer pole flange and the
    pin sockets must meet the two pins. Rotate until the bolt holes line up.
12. **Rear screws.** From the back, drive 6 x M3x6 through the rear flange (3.4 mm holes) into the 2.6 mm pilot holes of the
    front flange. Tighten evenly; do not over-tighten, PLA strips. (Optional: M3 heat-set inserts.)
13. **Cathode bracket.** Seat `cathode_bracket` on the flange chamfer at azimuth 0 and fix it with 2 x M3x6.
14. **Cathode.** Slide `cathode_body` into the collar from the front until its shoulder stops on the collar.

Disassembly is the reverse. Removing the rear cover (6 screws) opens the rear housing; lifting the front housing exposes the
outer magnetic circuit; the channel and anode lift out once the outer magnetic circuit is removed or even without it.

## Known limitations

- The inner stack, discharge channel and anode are slip-fit so they can be removed. They are held by gravity and by
  the front housing / screws, so with the thruster face-down and the front housing unscrewed they will fall out. For a
  rattle-free display model add a dab of removable putty or a drop of glue.
- The inner pole boss is a 0.05 mm radial clearance fit; if your printer prints tight, raise `CLR_PRESS` (0.10) in `params.py`.
- The 2.6 mm pilot holes assume self-tapping M3 into PLA; heat-set inserts would need 4.0 mm holes.

## Parts combined and further savings

Combined to cut parts and joints:
- Channel inner wall + outer wall + backplate -> one `discharge_channel` (saves 2 parts, 2 joints).
- Back plate + inner core -> one `yoke_core`.
- Outer pole + return tube -> one `outer_magnetic`.
- Front housing, bezel lip and mounting flange -> one `front_housing`.
- Bobbins carry only a bottom flange; the pole pieces themselves cap the coils (saves 2 flanges and an unsupportable overhang).

Where the mass is, and what could be trimmed (these are options; none is applied):
- `rear_cover` is the largest part (about 30% of the filament). It is invisible from the front. Lower `REAR_DEPTH` (34 mm) or
  `WALL_STD`; length target is 60-90 mm so depth cannot drop far (current envelope 64 mm).
- Coils are visual only: `OUT_COIL_R1` / `IN_COIL_R1` can be reduced to thin the windings.
- Hidden plates (`yoke_core` plate, pole flange) are only 2-2.5 mm; most of their volume prints as shell, so lower top/bottom layer counts to 3.
