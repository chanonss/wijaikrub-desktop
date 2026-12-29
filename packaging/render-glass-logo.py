"""Render WijaiKrub's 3D Gold Liquid Glass logo using the exact KrubOffice Blender Cycles pipeline
(adapted from KrubOffice/handoff/glass-logo/src/glass.py).

Usage:
  uv run --python 3.11 --with bpy --with pillow --with scikit-image --with scipy \
    packaging/render-glass-logo.py <out_512_or_1024.png> [size=1024] [samples=96]
"""
import bpy, sys, math, os
from mathutils import Vector
import numpy as np
from PIL import Image, ImageDraw, ImageFont
from skimage import measure
from scipy import ndimage as nd

out = os.path.abspath(sys.argv[1])
size = int(sys.argv[2]) if len(sys.argv) > 2 else 1024
spp = int(sys.argv[3]) if len(sys.argv) > 3 else 96
variant = sys.argv[4] if len(sys.argv) > 4 else 'gold'

# WijaiKrub purple gradient (matched in value/saturation to KhianKrub, KhitKrub, PhutKrub)
BG = ('#8656d6', '#4c1d95')

def lin(h):
    c = [int(h[i:i+2], 16) / 255 for i in (1, 3, 5)]
    return tuple(x / 12.92 if x <= .04045 else ((x + .055) / 1.055) ** 2.4 for x in c) + (1,)

bpy.ops.wm.read_factory_settings(use_empty=True)
S = bpy.context.scene
U = 1 / 100  # svg px -> scene units, origin = tile centre
def P(x, y): return ((x - 256) * U, (256 - y) * U)

# ---- 1. Rasterize upright Thai "ว" (Sarabun SemiBold, gently thickened to match Bold weight)
font_candidates = [
    "/Users/chanon/dev/KrubOffice/handoff/glass-logo/src/Sarabun-SemiBold.ttf",
    "/Users/chanon/dev/KrubOffice/wt-ui-polish-khian/dist/web/fonts/Sarabun-SemiBold.ttf",
    "/Users/chanon/dev/KrubOffice/khiankrub/dist/web/fonts/Sarabun-SemiBold.ttf",
]
font_path = next((p for p in font_candidates if os.path.exists(p)), None)
if not font_path:
    raise FileNotFoundError("Sarabun-SemiBold.ttf not found")

R = 4
N = 512 * R // 2  # 1024
k = N / 512       # 2.0

# Render "ว" at high resolution and center it in the 512px reference coordinate box (height ~304px, matching ข/ค/พ)
canvas_sz = N * 2  # 2048
tmp = Image.new('L', (canvas_sz, canvas_sz), 0)
dr = ImageDraw.Draw(tmp)
font = ImageFont.truetype(font_path, int(canvas_sz * 0.78))
bbox = dr.textbbox((0, 0), "ว", font=font)
gw, gh = bbox[2] - bbox[0], bbox[3] - bbox[1]
target_h = int(canvas_sz * (322 / 512))
scale_f = target_h / gh
font = ImageFont.truetype(font_path, int(canvas_sz * 0.78 * scale_f))
bbox = dr.textbbox((0, 0), "ว", font=font)
gw, gh = bbox[2] - bbox[0], bbox[3] - bbox[1]
ox = (canvas_sz - gw) / 2 - bbox[0] + int(canvas_sz * 0.008)
oy = (canvas_sz - gh) / 2 - bbox[1] - int(canvas_sz * 0.005)
# Draw with slight stroke_width so SemiBold matches Sarabun Bold's ~60px glass thickness
dr.text((ox, oy), "ว", fill=255, font=font, stroke_width=max(1, int(canvas_sz * 0.007)), stroke_fill=255)

m = np.asarray(tmp.resize((N, N), Image.LANCZOS)) / 255.0
sd = (nd.distance_transform_edt(m > .5) - nd.distance_transform_edt(m <= .5)) / k
sd = nd.gaussian_filter(sd, 2.4 * k)  # px, + inside

# ---- 2. Solid voxel SDF + marching cubes -> watertight 3D poured glass mesh
H = 60.0
B = 29.0
ZS = .80
st = 2
f = sd[::st, ::st]
vox = st / k
z = np.arange(-H / 2 - 3 * vox, H / 2 + 3 * vox, vox)
dz = np.abs(z) - (H / 2 - B)
qx = B - f
v = np.sqrt(np.maximum(qx, 0)[..., None] ** 2 + np.maximum(dz, 0)[None, None, :] ** 2) \
    + np.minimum(np.maximum(qx[..., None], dz[None, None, :]), 0) - B
v = nd.gaussian_filter(v.astype('f4'), 1.9)
ve, fa, _, _ = measure.marching_cubes(v, 0, step_size=1)
xs = ve[:, 1] * vox
ys = ve[:, 0] * vox
zs = ve[:, 2] * vox + z[0]
LIFT = float(os.environ.get('LIFT', 14))
V = np.stack([(xs - 256) * U, (256 - ys) * U, ((zs + H / 2) * ZS + LIFT) * U], 1)

me = bpy.data.meshes.new('glass')
me.from_pydata(V.tolist(), [], fa.tolist())
me.update()
ob = bpy.data.objects.new('glass', me)
S.collection.objects.link(ob)
for p in me.polygons:
    p.use_smooth = True
sm = ob.modifiers.new('s', 'SMOOTH')
sm.iterations = 30
sm.factor = .5

import bmesh
bm = bmesh.new()
bm.from_mesh(me)
bmesh.ops.recalc_face_normals(bm, faces=bm.faces)
bm.to_mesh(me)
bm.free()

# ---- 3. Materials (exact KrubOffice GLASSLOGO.1 shader)
def mat(name):
    M = bpy.data.materials.new(name)
    M.use_nodes = True
    return M, M.node_tree.nodes, M.node_tree.links

M, n, l = mat('glass')
b = n['Principled BSDF']
b.inputs['Base Color'].default_value = (1, 1, 1, 1)
b.inputs['Roughness'].default_value = .015
b.inputs['IOR'].default_value = 1.5
b.inputs['Transmission Weight'].default_value = 1
ab = n.new('ShaderNodeVolumeAbsorption')
col, den = {'gold': ((1, .78, .20, 1), 1.1), 'light': ((1, .84, .42, 1), .8), 'clear': ((.93, .97, 1, 1), .35)}[variant]
ab.inputs['Color'].default_value = col
ab.inputs['Density'].default_value = float(os.environ.get('DEN', den))
l.new(ab.outputs[0], n['Material Output'].inputs['Volume'])
me.materials.append(M)

# Tile: rounded square with WijaiKrub purple gradient, softly bevelled
cu = bpy.data.curves.new('tile', 'CURVE')
cu.dimensions = '2D'
cu.fill_mode = 'BOTH'
r = 108
pts = []
for cx, cy, a0 in ((396, 116, -90), (396, 396, 0), (116, 396, 90), (116, 116, 180)):
    for t in range(25):
        a = math.radians(a0 + t * 90 / 24)
        pts.append(P(cx + r * math.cos(a), cy + r * math.sin(a)))
sp = cu.splines.new('POLY')
sp.points.add(len(pts) - 1)
sp.use_cyclic_u = True
for q, (x, y) in zip(sp.points, pts):
    q.co = (x, y, 0, 1)
cu.extrude = .10
cu.bevel_depth = .05
cu.bevel_resolution = 6
cu.offset = -.05
tile_ob = bpy.data.objects.new('tile', cu)
S.collection.objects.link(tile_ob)
tile_ob.location.z = -.15

M, n, l = mat('tile')
b = n['Principled BSDF']
b.inputs['Roughness'].default_value = .42
b.inputs['Specular IOR Level'].default_value = .25
geo = n.new('ShaderNodeNewGeometry')
mp = n.new('ShaderNodeVectorMath')
mp.operation = 'DOT_PRODUCT'
mp.inputs[1].default_value = (.7 / 1.49, -1 / 1.49, 0)
mr = n.new('ShaderNodeMapRange')
mr.inputs[1].default_value = -2.5
mr.inputs[2].default_value = 2.5
rp = n.new('ShaderNodeValToRGB')
rp.color_ramp.elements[0].color = lin(BG[0])
rp.color_ramp.elements[1].color = lin(BG[1])
l.new(geo.outputs['Position'], mp.inputs[0])
l.new(mp.outputs['Value'], mr.inputs[0])
l.new(mr.outputs[0], rp.inputs[0])
l.new(rp.outputs[0], b.inputs['Base Color'])
b.inputs['Emission Strength'].default_value = float(os.environ.get('EMI', .12))
l.new(rp.outputs[0], b.inputs['Emission Color'])
cu.materials.append(M)

def img(name, a):
    I = bpy.data.images.new(name, a.shape[1], a.shape[0], float_buffer=True, is_data=True)
    q = np.ones(a.shape + (4,), 'f4')
    q[..., :3] = a[::-1, :, None]
    I.pixels.foreach_set(q.ravel())
    I.update()
    T = n.new('ShaderNodeTexImage')
    T.image = I
    T.extension = 'CLIP'
    l.new(uv.outputs[0], T.inputs[0])
    return T

uv = n.new('ShaderNodeVectorMath')
uv.operation = 'MULTIPLY_ADD'
uv.inputs[1].default_value = (1 / 5.12, 1 / 5.12, 0)
uv.inputs[2].default_value = (.5, .5, 0)
l.new(geo.outputs['Position'], uv.inputs[0])

g = 512
yy, xx = np.mgrid[0:g, 0:g]
t_coord = (xx + yy * 1.25)
ss = lambda a, b, x: np.clip((x - a) / (b - a), 0, 1) ** 2 * (3 - 2 * np.clip((x - a) / (b - a), 0, 1))
band = ss(430, 436, t_coord) * (1 - ss(560, 566, t_coord)) + .7 * ss(590, 596, t_coord) * (1 - ss(622, 628, t_coord))
f5 = nd.zoom(sd, 512 / N, order=1)[:g, :g]
ca = nd.gaussian_filter(ss(10, 27, f5), 5)
ca = nd.shift(ca, (35, 24), order=1) * (f5 < 60)
T1 = img('band', band.astype('f4'))
T2 = img('caustic', ca.astype('f4'))

GL = {'gold': ((1, .69, .09, 1), .87, 1.15), 'light': ((1, .80, .36, 1), .5, 1.1), 'clear': ((.90, .96, 1, 1), .30, 1.0)}[variant]
lp = n.new('ShaderNodeLightPath')
em = n.new('ShaderNodeEmission')
em.inputs[1].default_value = GL[2]

def lean(nt, ln, vec, lo, hi):
    dt = nt.new('ShaderNodeVectorMath')
    dt.operation = 'DOT_PRODUCT'
    dt.inputs[1].default_value = (-.62, .78, 0)
    ln.new(vec, dt.inputs[0])
    m_node = nt.new('ShaderNodeMapRange')
    m_node.interpolation_type = 'SMOOTHSTEP'
    m_node.inputs[1].default_value = -.75
    m_node.inputs[2].default_value = .75
    m_node.inputs[3].default_value = lo
    m_node.inputs[4].default_value = hi
    ln.new(dt.outputs['Value'], m_node.inputs[0])
    return m_node.outputs[0]

neg = n.new('ShaderNodeVectorMath')
neg.operation = 'SCALE'
neg.inputs['Scale'].default_value = -1
l.new(geo.outputs['Incoming'], neg.inputs[0])
LO, HI = float(os.environ.get('LO', .26)), float(os.environ.get('HI', 1.9))
l.new(lean(n, l, neg.outputs[0], LO * GL[2], HI * GL[2]), em.inputs[1])
mu = n.new('ShaderNodeMath')
mu.operation = 'MULTIPLY'
mu.inputs[1].default_value = float(os.environ.get('MIX', GL[1]))
mx = n.new('ShaderNodeMixShader')

SH = float(os.environ.get('SHEEN', .05))
CA = float(os.environ.get('CAUS', .34))
BT = float(os.environ.get('BAND', .75))

def mix(a, bb, fac, k_fac, mode='MIX'):
    q = n.new('ShaderNodeMix')
    q.data_type = 'RGBA'
    q.blend_type = mode
    q.clamp_factor = False
    h = n.new('ShaderNodeMath')
    h.operation = 'MULTIPLY'
    h.inputs[1].default_value = k_fac
    l.new(fac, h.inputs[0])
    l.new(h.outputs[0], q.inputs[0])
    for z_, w_ in ((q.inputs[6], a), (q.inputs[7], bb)):
        if isinstance(w_, tuple):
            z_.default_value = w_
        else:
            l.new(w_, z_)
    return q.outputs[2]

base = mix(rp.outputs[0], (1, 1, 1, 1), T1.outputs[0], SH)
l.new(base, b.inputs['Base Color'])
glow = mix(rp.outputs[0], GL[0], T2.outputs[0], CA)
l.new(glow, b.inputs['Emission Color'])
es = n.new('ShaderNodeMath')
es.operation = 'MULTIPLY_ADD'
es.inputs[1].default_value = CA
es.inputs[2].default_value = .12
l.new(T2.outputs[0], es.inputs[0])
l.new(es.outputs[0], b.inputs['Emission Strength'])
deep = tuple(x * .62 for x in GL[0][:3]) + (1,)
l.new(mix(deep, tuple(min(1.6, x * 1.35 + .12) for x in GL[0][:3]) + (1,), T1.outputs[0], BT), em.inputs[0])
l.new(lp.outputs['Is Transmission Ray'], mu.inputs[0])
l.new(mu.outputs[0], mx.inputs[0])
l.new(b.outputs[0], mx.inputs[1])
l.new(em.outputs[0], mx.inputs[2])
l.new(mx.outputs[0], n['Material Output'].inputs['Surface'])

# ---- 4. Studio lighting & Cycles render
def area(loc, sx, sy, pw, c=(1, 1, 1), cam=False, tgt=(0, 0, 0)):
    L = bpy.data.lights.new('a', 'AREA')
    L.shape = 'RECTANGLE'
    L.size = sx
    L.size_y = sy
    L.energy = pw
    L.color = c
    o = bpy.data.objects.new('a', L)
    S.collection.objects.link(o)
    o.location = loc
    o.rotation_euler = (Vector(tgt) - Vector(loc)).to_track_quat('-Z', 'Y').to_euler()
    o.visible_camera = cam
    return o

area((-4.2, 5.6, 7.5), 1.6, 1.6, float(os.environ.get('KEY', 450)), (1, .97, .92))
area((-7, 1, 3.2), 1.0, 6, 130)
area((0, 7.5, 3.0), 6, .8, 150)
area((6.5, -3.5, 2.6), .8, 5, 90, (1, .93, .8))
area((0, 0, 13), 9, 9, 60)

W = bpy.data.worlds.new('w')
S.world = W
W.use_nodes = True
W.node_tree.nodes['Background'].inputs[0].default_value = (.75, .85, 1, 1)
W.node_tree.nodes['Background'].inputs[1].default_value = .32
wn, wl = W.node_tree.nodes, W.node_tree.links
lp_w = wn.new('ShaderNodeLightPath')
b2 = wn.new('ShaderNodeBackground')
b2.inputs[0].default_value = GL[0]
b2.inputs[1].default_value = float(os.environ.get('RIM', .75))
wm = wn.new('ShaderNodeMixShader')
tc = wn.new('ShaderNodeTexCoord')
wl.new(lean(wn, wl, tc.outputs['Generated'], LO * .8, HI * 1.1), b2.inputs[1])
wl.new(lp_w.outputs['Is Transmission Ray'], wm.inputs[0])
wl.new(wn['Background'].outputs[0], wm.inputs[1])
wl.new(b2.outputs[0], wm.inputs[2])
wl.new(wm.outputs[0], wn['World Output'].inputs[0])

cam = bpy.data.cameras.new('c')
co = bpy.data.objects.new('c', cam)
S.collection.objects.link(co)
S.camera = co
co.location = (0, 0, 22)
cam.angle = 2 * math.atan(2.56 / 22)

S.render.engine = 'CYCLES'
c = S.cycles
c.device = 'CPU'
c.samples = spp
c.use_denoising = True
c.denoiser = 'OPENIMAGEDENOISE'
c.max_bounces = 16
c.transmission_bounces = 14
c.glossy_bounces = 6
c.caustics_refractive = True
c.caustics_reflective = False
c.blur_glossy = .6
c.sample_clamp_indirect = 6
S.render.film_transparent = True
S.render.resolution_x = S.render.resolution_y = size
S.view_settings.view_transform = 'Standard'
S.view_settings.look = 'None'
S.render.image_settings.file_format = 'PNG'
S.render.image_settings.color_mode = 'RGBA'
S.render.filepath = out
bpy.ops.render.render(write_still=True)
print("Rendered:", out)
