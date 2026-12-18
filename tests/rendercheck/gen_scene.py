#!/usr/bin/env python3
"""Builds a synthetic Knytt Stories install + level, and the expected pictures,
independently of the Pascal code (numpy)."""
import gzip, os, random, struct, sys
import numpy as np
from PIL import Image

root = sys.argv[1]
ks = os.path.join(root, 'KS'); lvl = os.path.join(root, 'Level'); exp = os.path.join(root, 'expected')
for d in (ks + '/Data/Tilesets', ks + '/Data/Gradients', ks + '/Data/Objects/Bank1', lvl, exp):
    os.makedirs(d, exist_ok=True)
rnd = random.Random(12345)

# ---------- assets ----------
def tile_sheet(seed, rgba):
    r = random.Random(seed)
    a = np.zeros((192, 384, 4), np.uint8)
    for t in range(128):
        ty, tx = (t // 16) * 24, (t % 16) * 24
        col = [r.randrange(30, 250) for _ in range(3)]
        a[ty:ty+24, tx:tx+24, :3] = col
        a[ty:ty+24, tx:tx+24, 3] = 255
        # distinct stripe so tiles are not flat
        a[ty+t % 24, tx:tx+24, :3] = [255 - col[0], col[1] // 2, 255 - col[2]]
        # magenta corner (transparent for RGB sheets), smooth alpha for RGBA sheets
        a[ty:ty+6, tx:tx+6, :3] = [255, 0, 255]
        if rgba:
            for i in range(6):
                a[ty+i, tx:tx+6, 3] = 40 * i          # 0..200 partial alpha ramp
        # row of fully magenta pixels on the right edge
        a[ty+10:ty+14, tx+20:tx+24, :3] = [255, 0, 255]
    return a
ts1 = tile_sheet(1, False)[..., :3]
Image.fromarray(ts1, 'RGB').save(ks + '/Data/Tilesets/Tileset1.png')
ts2 = tile_sheet(2, True)
Image.fromarray(ts2, 'RGBA').save(ks + '/Data/Tilesets/Tileset2.png')

g1 = np.zeros((240, 4, 3), np.uint8)
for y in range(240): g1[y, :] = [20 + y // 2, 60 + y // 3, 160 - y // 3]
Image.fromarray(g1, 'RGB').save(ks + '/Data/Gradients/Gradient1.png')
g2 = np.zeros((240, 600, 4), np.uint8)
for x in range(600): g2[:, x] = [200 - x // 4, 40 + x // 5, 90 + (x % 50), 100]   # alpha 100 must be ignored
Image.fromarray(g2, 'RGBA').save(ks + '/Data/Gradients/Gradient2.png')

o1 = np.zeros((24, 24, 4), np.uint8)
for y in range(24):
    for x in range(24):
        d = ((x - 11.5) ** 2 + (y - 11.5) ** 2) ** 0.5
        o1[y, x] = [255, 200 - y * 4, 30 + x * 5, int(max(0, min(255, (12 - d) * 40)))]
Image.fromarray(o1, 'RGBA').save(ks + '/Data/Objects/Bank1/Object1.png')
o2 = np.zeros((24, 48, 3), np.uint8)
o2[:, :] = [255, 0, 255]
o2[4:20, 2:46] = [30, 200, 60]
o2[8:16, 20:28] = [255, 255, 0]
im = Image.fromarray(o2, 'RGB').convert('P', palette=Image.ADAPTIVE, colors=16)
im.save(ks + '/Data/Objects/Bank1/Object2.png')       # palette PNG, magenta keyed, wider than a cell
Image.new('RGB', (48, 48), (1, 2, 3)).save(ks + '/Data/Objects/Bank1/Bank.png')

# ---------- rooms ----------
def mkroom(seed, bg):
    r = random.Random(seed)
    R = {'tiles': [], 'objs': [], 'ta': 1, 'tb': 2, 'bg': bg}
    for l in range(4):
        L = [0] * 250
        for i in range(250):
            if r.random() < (0.55 if l < 3 else 0.2):
                L[i] = r.randrange(1, 256)       # bit 7 selects tileset B
        R['tiles'].append(L)
    for l in range(4):
        O = [0] * 250; B = [0] * 250
        for i in range(250):
            if r.random() < 0.08:
                O[i] = r.choice([1, 2]); B[i] = 1
        R['objs'].append((O, B))
    return R
rooms = {}
rooms[(1000, 1000)] = mkroom(1, 1)
rooms[(1001, 1000)] = mkroom(2, 2)
rooms[(999, 1000)] = mkroom(3, 1)
rooms[(1000, 999)] = mkroom(4, 2)
rooms[(1000, 1001)] = mkroom(5, 1)
# forced overlap in layer 4 of the centre room: wide object 2 at (x5,y3), object 1 right next to it
O, B = rooms[(1000, 1000)]['objs'][0]
for i in range(250): O[i] = 0
O[3 * 25 + 5] = 2; B[3 * 25 + 5] = 1
O[3 * 25 + 6] = 1; B[3 * 25 + 6] = 1
# an object at the right edge of the left neighbour and one at the bottom of the up neighbour
O, B = rooms[(999, 1000)]['objs'][0]; O[4 * 25 + 24] = 2; B[4 * 25 + 24] = 1
O, B = rooms[(1000, 999)]['objs'][1]; O[9 * 25 + 7] = 2; B[9 * 25 + 7] = 1

buf = bytearray()
for (x, y), R in rooms.items():
    buf += ('x%dy%d' % (x, y)).encode() + b'\0'
    buf += bytes([0xBE, 0x0B, 0x00, 0x00])
    for L in R['tiles']: buf += bytes(L)
    for O, B in R['objs']: buf += bytes(O) + bytes(B)
    buf += bytes([R['ta'], R['tb'], 0, 0, 0, R['bg']])
with gzip.open(lvl + '/Map.bin', 'wb') as f: f.write(bytes(buf))
open(lvl + '/World.ini', 'w').write('[World]\nFormat=4\nName=Test\nAuthor=Test\n\n')
open(lvl + '/DefaultSavegame.ini', 'w').write('[Positions]\nX Map=1000\nY Map=1000\nX Pos=0\nY Pos=0\n[Powers]\n')

# ---------- expected pictures ----------
def sprite(path):
    im = Image.open(path)
    if im.mode in ('RGBA', 'LA'):
        return np.array(im.convert('RGBA'))
    rgb = np.array(im.convert('RGB'))
    a = np.dstack([rgb, np.full(rgb.shape[:2], 255, np.uint8)])
    key = (rgb[..., 0] == 255) & (rgb[..., 1] == 0) & (rgb[..., 2] == 255)
    a[key] = 0
    return a
tsets = {1: sprite(ks + '/Data/Tilesets/Tileset1.png'), 2: sprite(ks + '/Data/Tilesets/Tileset2.png')}
for k in tsets: tsets[k][0:24, 0:24] = 0            # tile 0 forced transparent
grads = {i: np.array(Image.open(ks + '/Data/Gradients/Gradient%d.png' % i).convert('RGB')) for i in (1, 2)}
objs = {1: sprite(ks + '/Data/Objects/Bank1/Object1.png'), 2: sprite(ks + '/Data/Objects/Bank1/Object2.png')}

def blit(dst, src, dx, dy, blend):
    h, w = src.shape[:2]
    sx = sy = 0
    if dx < 0: sx = -dx; w += dx; dx = 0
    if dy < 0: sy = -dy; h += dy; dy = 0
    w = min(w, dst.shape[1] - dx); h = min(h, dst.shape[0] - dy)
    if w <= 0 or h <= 0: return
    s = src[sy:sy+h, sx:sx+w].astype(np.float64); d = dst[dy:dy+h, dx:dx+w].astype(np.float64)
    if not blend:
        dst[dy:dy+h, dx:dx+w] = src[sy:sy+h, sx:sx+w]; return
    sa = s[..., 3:4] / 255.0; da = d[..., 3:4] / 255.0
    oa = sa + da * (1 - sa)
    with np.errstate(invalid='ignore', divide='ignore'):
        oc = np.where(oa > 0, (s[..., :3] * sa + d[..., :3] * da * (1 - sa)) / oa, 0)
    dst[dy:dy+h, dx:dx+w, :3] = np.round(oc); dst[dy:dy+h, dx:dx+w, 3] = np.round(oa[..., 0] * 255)

def render(cur, neighbors, blend_obj):
    W, H = (650, 290) if neighbors else (600, 240)
    cx, cy = cur
    if neighbors:
        regs = [(25, 25, 265, 625, 25, 25, rooms.get((cx, cy))),
                (25, 0, 265, 24, -576, 25, rooms.get((cx - 1, cy))),
                (0, 25, 24, 625, 25, -216, rooms.get((cx, cy - 1))),
                (25, 626, 265, 649, 626, 25, rooms.get((cx + 1, cy))),
                (266, 25, 290, 625, 25, 266, rooms.get((cx, cy + 1)))]
    else:
        regs = [(0, 0, 240, 600, 0, 0, rooms.get((cx, cy)))]
    bkg = np.zeros((H, W, 4), np.uint8)
    lay = [np.zeros((H, W, 4), np.uint8) for _ in range(8)]
    for (t, l, b, r, xo, yo, R) in regs:
        if R is None: continue
        g = grads[R['bg']]; gh, gw = g.shape[:2]
        for y in range(t, b):
            for x in range(l, r):
                bkg[y, x, :3] = g[(y - yo) % gh, (x - xo) % gw]; bkg[y, x, 3] = 255
        for li in range(4):
            for ry in range((t - yo) // 24, (b - yo + 23) // 24 + 1):
                if not 0 <= ry < 10: continue
                for rx in range((l - xo) // 24, (r - xo + 23) // 24 + 1):
                    if not 0 <= rx < 25: continue
                    tv = R['tiles'][li][ry * 25 + rx]
                    ts = tsets[2 if tv >= 128 else 1]
                    ti = tv & 0x7f
                    blit(lay[li], ts[(ti // 16) * 24:(ti // 16) * 24 + 24, (ti % 16) * 24:(ti % 16) * 24 + 24], rx * 24 + xo, ry * 24 + yo, False)
        for li in range(4):
            O, B = R['objs'][li]
            for ry in range((t - yo) // 24, (b - yo) // 24 + 1):
                if not 0 <= ry < 10: continue
                for rx in range((l - xo) // 24, (r - xo) // 24 + 1):
                    if not 0 <= rx < 25: continue
                    o = O[ry * 25 + rx]
                    if o == 0: continue
                    blit(lay[4 + li], objs[o], rx * 24 + xo, ry * 24 + yo, blend_obj)
    out = np.zeros((H, W, 4), np.uint8); out[..., :3] = 0x7f; out[..., 3] = 255
    blit(out, bkg, 0, 0, True)
    for n in (0, 1, 2, 4, 5, 3, 6, 7):
        blit(out, lay[n], 0, 0, True)
    return out[..., :3]
for name, nb, bl in (('plain', False, False), ('neigh', True, False), ('blend', True, True)):
    Image.fromarray(render((1000, 1000), nb, bl), 'RGB').save('%s/%s.png' % (exp, name))
print('scene written to', root)
