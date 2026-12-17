"""Print-orientation transforms: assembled shape -> shape sitting on the bed (z>=0, XY-centred)."""
import params as P
import registry as R


def _to_bed(s):
    bb = s.val().BoundingBox()
    cx, cy = (bb.xmin + bb.xmax) / 2, (bb.ymin + bb.ymax) / 2
    return s.translate((-cx, -cy, -bb.zmin))


def print_oriented(name, shape):
    s = shape
    if name == "cathode_body":
        # undo placement: bring the cathode axis back to vertical, nose up
        s = s.translate((-P.CATH_BASE_R, 0, -P.CATH_FOOT_Z)).rotate((0, 0, 0), (0, 1, 0), P.CATH_TILT)
    elif R.BY_NAME[name]["flip"]:
        s = s.rotate((0, 0, 0), (1, 0, 0), 180)
    return _to_bed(s)
