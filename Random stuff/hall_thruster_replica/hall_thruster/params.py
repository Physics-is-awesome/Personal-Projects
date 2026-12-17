"""
Central parameter file for the printable SPT-100-style Hall thruster replica.

Coordinate system (used by EVERY module):
  +Z = thrust axis (exhaust direction).  Z = 0 is the interface plane between the
  rear cover and the front housing, i.e. the REAR face of the magnetic yoke plate.
  Radial dimensions are measured from the Z axis.  Cathode sits at azimuth 0 (+X).
  All lengths in mm.

Provenance tags used in comments and docs/DIMENSION_PROVENANCE.md:
  [D] documented in a published source (full-scale value, then multiplied by SCALE)
  [E] estimated by the designer (plausible, NOT documented)
  [P] modified for 3D printing / assembly
"""
import math

# ----------------------------------------------------------------- scaling
SCALE = 0.65          # [P] uniform scale applied to documented full-scale SPT-100 values

# ------------------------------------------- documented SPT-100 (full scale) [D]
# Channel centreline 85 mm, width 15 mm, length 25 mm  -> OD 100 / ID 70.
#   Hofer 2007 / Reid & Gallimore 2007, as tabulated in arXiv:1805.06120 (Table 1)
#   Goebel & Katz (JPL, Fundamentals of Electric Propulsion, ch.7): OD 10 cm, ID 7 cm
# NOTE: NASA CR-195379 quotes ID 5.6 cm; this conflicts with the two sources above.
#   The 100/70 pair is used because it is self-consistent with the 85 mm / 15 mm figures.
# Cathode exit plane ~1 cm downstream of the thruster exit plane (NASA CR-195379).
SPT100_CH_OD = 100.0
SPT100_CH_ID = 70.0
SPT100_CH_LEN = 25.0
SPT100_CATHODE_DOWNSTREAM = 10.0

# ----------------------------------------------------------- channel (scaled)
R_CH_OUT = SPT100_CH_OD / 2 * SCALE          # 32.5  channel outer-wall inner surface
R_CH_IN = SPT100_CH_ID / 2 * SCALE           # 22.75 channel inner-wall outer surface
CH_LEN = SPT100_CH_LEN * SCALE               # 16.25 anode face to exit plane
CATH_DOWNSTREAM = SPT100_CATHODE_DOWNSTREAM * SCALE

# ------------------------------------------------------------ printing rules [P]
LAYER = 0.20
NOZZLE = 0.40
WALL_THIN = 1.2          # minimum structural wall (3 perimeters)
WALL_STD = 1.6           # housing / shell walls (4 perimeters)
CLR = 0.15               # radial sliding clearance between mating parts
CLR_PRESS = 0.05         # light press-fit clearance (pins, bosses)
M3_CLEAR = 3.4           # M3 clearance hole
M3_PILOT = 2.6           # M3 self-tapping pilot hole in PLA
M3_PILOT_DEPTH = 3.9     # blind depth from the rear face of the front flange (chamfer surface is at z=4.6 at R=56)
INFILL = 0.15            # gyroid, used in filament estimate

# ----------------------------------------------------------------- channel [P]/[E]
CH_WALL_T = 1.2          # ceramic wall thickness
BP_T = 1.0               # channel backplate thickness
R_CWI0 = R_CH_IN - CH_WALL_T          # inner wall inner radius 21.55
R_CWO1 = R_CH_OUT + CH_WALL_T         # outer wall outer radius 33.70
ANODE_T = 1.2
ANODE_R0 = R_CH_IN + CLR + 0.05       # 22.95
ANODE_R1 = R_CH_OUT - CLR - 0.05      # 32.30
N_INJ = 24
INJ_D = 0.8
R_INJ = 0.5 * (ANODE_R0 + ANODE_R1)   # injection hole circle (27.6)
KEY_W = 1.6              # anode key notch / channel key rib width
KEY_H = 0.6              # key depth

# ----------------------------------------------------- axial stack (Z from yoke) [E]
YOKE_T = 2.0
MANI_Z0 = YOKE_T
MANI_H = 2.8
MANI_R0 = 22.5
MANI_R1 = 32.5
MANI_GR0, MANI_GR1, MANI_GD = 24.0, 31.0, 1.4   # distribution groove
BP_Z0 = MANI_Z0 + MANI_H                        # 4.8
BP_Z1 = BP_Z0 + BP_T                            # 5.8
ANODE_Z0 = BP_Z1
ANODE_Z1 = ANODE_Z0 + ANODE_T                   # 7.0  (channel floor)
Z_EXIT = ANODE_Z1 + CH_LEN                      # 23.25 channel exit plane
POLE_SETBACK = 2.0       # [E] pole faces sit slightly behind exit plane
Z_POLE_TOP = Z_EXIT - POLE_SETBACK              # 21.25
POLE_T = 2.5
Z_POLE_BOT = Z_POLE_TOP - POLE_T                # 18.75

# ------------------------------------------------------------- magnetic circuit [E]
YOKE_R = 50.85
CORE_RO = 10.0
CORE_RI = CORE_RO - WALL_STD                     # hollow inner core
INNER_POLE_R = R_CWI0 - CLR                      # 21.40
INNER_POLE_BOSS_R = CORE_RI - CLR_PRESS          # press-fit boss into core
OUTER_TUBE_RI = 51.0
OUTER_TUBE_RO = 52.2
OUTER_POLE_RI = R_CWO1 + CLR                     # 33.85

# bobbins and coils (inner and outer)
BOB_TUBE_T = 1.2
BOB_FL_T = 1.0
IN_BOB_RI = CORE_RO + CLR
IN_BOB_RO = IN_BOB_RI + BOB_TUBE_T
IN_BOB_FL_R = 19.5
IN_COIL_R1 = IN_BOB_FL_R - 0.3
OUT_BOB_RI = R_CWO1 + 0.5
OUT_BOB_RO = OUT_BOB_RI + BOB_TUBE_T
OUT_BOB_FL_R = 43.0
OUT_COIL_R1 = OUT_BOB_FL_R - 1.0
BOB_Z0 = YOKE_T
BOB_Z1 = Z_POLE_BOT
N_GROOVES = 9            # visual winding turns

# ------------------------------------------------------------------- housings
HOUSING_RO = 54.0        # [P] body OD 108
HOUSING_RI = HOUSING_RO - WALL_STD               # 52.4
FLANGE_R = 58.0          # [P] mounting flange OD 116
FRONT_FLANGE_T = 2.6
REAR_FLANGE_T = 2.6
CHAMFER = 4.0            # 45-degree underside so flange prints without supports
LIP_RI = 46.0            # front bezel inner radius
Z_HOUSING_TOP = Z_POLE_TOP + 1.75                # 23.0
REAR_DEPTH = 34.0        # [E] rear cover depth (display envelope)
REAR_CAP_T = 2.4         # [P] cap thickness (rear detail is recessed so the cap prints flat on the bed)
LEDGE_RI = 49.5
LEDGE_T = 1.6

# ------------------------------------------------------------ fasteners / pins
FLANGE_HOLE_R = 56.0
M3_AZ = [30 + 60 * k for k in range(6)]          # assembly screws
MOUNT_AZ = [60, 120, 240, 300]                   # satellite mounting holes
MOUNT_D = 4.5
PIN_D = 3.0
PIN_L = 5.0
PIN_AZ = [0, 170]

# ----------------------------------------------------------------- gas feed [E]
FEED_R = R_INJ
FEED_AZ = 0
STUB_D = 3.0
STUB_L = 3.0

# ---------------------------------------------------------------------- cathode
CATH_AZ = 0.0
CATH_BASE_R = 65.0       # [E] axis radius at the foot
CATH_TILT = 12.0         # [E] degrees, tip leans toward thruster axis
CATH_RO = 4.6
CATH_WALL = 1.2
CATH_FOOT_Z = FRONT_FLANGE_T
CATH_TIP_Z = Z_EXIT + CATH_DOWNSTREAM            # [D] exit plane 1 cm (scaled) downstream
BRK_FOOT_T = 5.0         # [P] foot is conformal to the flange chamfer, so it is thick
BRK_FOOT_R0, BRK_FOOT_R1, BRK_FOOT_W = 54.0, 71.5, 14.0
BRK_COLLAR_RO = CATH_RO + CLR + 1.8
BRK_COLLAR_L = 12.0

# ------------------------------------------------------------ envelope / checks
BUILD_VOLUME = (256.0, 256.0, 256.0)   # Bambu X1/P1 class (user design limit is 150 mm)
USER_BBOX = (150.0, 150.0, 150.0)
MAX_OVERHANG_DEG = 45.0
