"""Offscreen renders (VTK): assembled, exploded, longitudinal section, rear view."""
import os
import sys
import numpy as np
import vtk
from vtk.util import numpy_support
import cadquery as cq
import params as P
import registry as R
import assemble as A

IMG = os.path.join(A.OUT, "images")


def _polydata(shape, tol=0.05):
    verts, tris = shape.val().tessellate(tol, 0.2)
    pts = vtk.vtkPoints()
    for v in verts:
        pts.InsertNextPoint(v.x, v.y, v.z)
    cells = vtk.vtkCellArray()
    for t in tris:
        cells.InsertNextCell(3)
        for i in t:
            cells.InsertCellPoint(i)
    pd = vtk.vtkPolyData()
    pd.SetPoints(pts)
    pd.SetPolys(cells)
    nrm = vtk.vtkPolyDataNormals()
    nrm.SetInputData(pd)
    nrm.SetFeatureAngle(40)
    nrm.SplittingOn()
    nrm.Update()
    return nrm.GetOutput()


def render(shapes, fname, cam_dir, zoom=1.0, size=(1800, 1200), dz=None, focal=None):
    ren = vtk.vtkRenderer()
    ren.SetBackground(0.97, 0.97, 0.98)
    ren.SetBackground2(0.80, 0.82, 0.86)
    ren.GradientBackgroundOn()
    for name, lst in shapes.items():
        col = R.COLORS[R.BY_NAME[name]["color"]]
        for s in lst:
            if dz and dz.get(name):
                s = s.translate((0, 0, dz[name]))
            m = vtk.vtkPolyDataMapper()
            m.SetInputData(_polydata(s))
            a = vtk.vtkActor()
            a.SetMapper(m)
            pr = a.GetProperty()
            pr.SetColor(*col)
            pr.SetSpecular(0.35 if name in ("anode", "yoke_core", "inner_pole", "outer_magnetic", "cathode_body") else 0.15)
            pr.SetSpecularPower(30)
            pr.SetAmbient(0.25)
            ren.AddActor(a)
    win = vtk.vtkRenderWindow()
    win.SetOffScreenRendering(1)
    win.SetMultiSamples(8)
    win.AddRenderer(ren)
    win.SetSize(*size)
    cam = ren.GetActiveCamera()
    ren.ResetCamera()
    b = ren.ComputeVisiblePropBounds()
    fp = focal or [(b[0] + b[1]) / 2, (b[2] + b[3]) / 2, (b[4] + b[5]) / 2]
    d = max(b[1] - b[0], b[3] - b[2], b[5] - b[4]) * 2.2 / zoom
    dirv = np.array(cam_dir, float)
    dirv /= np.linalg.norm(dirv)
    cam.SetFocalPoint(*fp)
    cam.SetPosition(*(np.array(fp) + dirv * d))
    cam.SetViewUp(0, 0, 1)
    ren.ResetCameraClippingRange()
    light = vtk.vtkLight()
    light.SetLightTypeToCameraLight()
    light.SetPosition(-1, 1, 1)
    light.SetIntensity(0.9)
    ren.AddLight(light)
    win.Render()
    w2i = vtk.vtkWindowToImageFilter()
    w2i.SetInput(win)
    w2i.Update()
    wr = vtk.vtkPNGWriter()
    wr.SetFileName(os.path.join(IMG, fname))
    wr.SetInputData(w2i.GetOutput())
    wr.Write()
    print("wrote", fname)


def main():
    os.makedirs(IMG, exist_ok=True)
    shapes = R.assembled_shapes()
    # exit-plane side (+Z), cathode (+X) on the right
    render(shapes, "assembled_front.png", (0.55, -1.0, 0.75))
    render(shapes, "assembled_rear.png", (0.6, 1.0, -0.65))
    render(shapes, "assembled_side.png", (0.0, -1.0, 0.15))
    dz = {r["name"]: r["explode"] for r in R.REG}
    render(shapes, "exploded.png", (0.0, -1.0, 0.45), dz=dz, size=(1600, 1800), zoom=0.95)
    sec = A.section_shapes(0.0)
    render(sec, "section_longitudinal.png", (0.0, -1.0, 0.0), zoom=1.1, size=(1800, 1000))
    render(sec, "section_iso.png", (0.4, -1.0, 0.45), zoom=1.0)


if __name__ == "__main__":
    main()
