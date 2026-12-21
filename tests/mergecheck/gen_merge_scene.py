#!/usr/bin/env python3
"""Synthetic Knytt Stories install + a source level + a target level whose custom assets collide
in every interesting way (see the table in check_merge.py)."""
import gzip, os, random, sys
import numpy as np
from PIL import Image

root = sys.argv[1]
ks, src, tgt = (os.path.join(root, d) for d in ('KS', 'src', 'tgt'))
for d in (ks + '/Data/Tilesets', ks + '/Data/Gradients', ks + '/Data/Objects/Bank1',
          src + '/Tilesets', src + '/Gradients', src + '/Music', src + '/Ambiance',
          tgt + '/Tilesets', tgt + '/Gradients', tgt + '/Music', tgt + '/Ambiance', root + '/out'):
    os.makedirs(d, exist_ok=True)

def sheet(seed):
    r = random.Random(seed)
    a = np.zeros((192, 384, 3), np.uint8)
    for t in range(128):
        ty, tx = (t // 16) * 24, (t % 16) * 24
        col = [r.randrange(30, 250) for _ in range(3)]
        a[ty:ty+24, tx:tx+24] = col
        a[ty + t % 24, tx:tx+24] = [255 - col[0], col[1] // 2, 255 - col[2]]
        a[ty:ty+5, tx:tx+5] = [255, 0, 255]
    return Image.fromarray(a, 'RGB')
def grad(seed):
    r = random.Random(seed); c = [r.randrange(20, 230) for _ in range(3)]
    a = np.zeros((240, 1, 3), np.uint8)
    for y in range(240): a[y, 0] = [min(255, c[0] + y // 3), c[1], max(0, c[2] - y // 4)]
    return Image.fromarray(a, 'RGB')
def blob(seed, n=3000): return bytes(random.Random(seed).randrange(256) for _ in range(n))

# stock
for n, s in ((1, 11), (2, 12), (3, 13)):
    sheet(s).save('%s/Data/Tilesets/Tileset%d.png' % (ks, n)); grad(s + 100).save('%s/Data/Gradients/Gradient%d.png' % (ks, n))
o = np.zeros((24, 24, 4), np.uint8); o[4:20, 4:20] = [250, 80, 40, 255]; o[10:14, 10:14, 3] = 90
Image.fromarray(o, 'RGBA').save(ks + '/Data/Objects/Bank1/Object1.png')

# source level
sheet(50).save(src + '/Tilesets/Tileset5.png'); sheet(70).save(src + '/Tilesets/Tileset7.png')
grad(201).save(src + '/Gradients/Gradient1.png'); grad(209).save(src + '/Gradients/Gradient9.png')
open(src + '/Music/Song1.ogg', 'wb').write(blob(1)); open(src + '/Music/Song2.ogg', 'wb').write(blob(2))
open(src + '/Ambiance/Ambi3.ogg', 'wb').write(blob(3))
# files in the source level folder that no room of it uses: new numbers must stay away from them too
sheet(40).save(src + '/Tilesets/Tileset4.png'); open(src + '/Music/Song3.ogg', 'wb').write(blob(33))
# target level
sheet(51).save(tgt + '/Tilesets/Tileset5.png'); sheet(70).save(tgt + '/Tilesets/Tileset6.png')     # 6 == source 7
sheet(22).save(tgt + '/Tilesets/Tileset2.png')                                                       # overrides stock 2
open(tgt + '/Music/Song2.ogg', 'wb').write(blob(99)); open(tgt + '/Ambiance/Ambi4.ogg', 'wb').write(blob(3))   # Ambi4 == source Ambi3

def room(seed, A, B, bg, music, ambA, ambB):
    r = random.Random(seed)
    tiles = [[(r.randrange(1, 256) if r.random() < 0.5 else 0) for _ in range(250)] for _ in range(4)]
    objs = []
    for _ in range(4):
        O = [0] * 250; B_ = [0] * 250
        for i in range(250):
            if r.random() < 0.05: O[i] = 1; B_[i] = 1
        objs.append((O, B_))
    return dict(tiles=tiles, objs=objs, hdr=[A, B, ambA, ambB, music, bg])
def write(level, rooms):
    buf = bytearray()
    for (x, y), R in rooms.items():
        buf += ('x%dy%d' % (x, y)).encode() + b'\0' + bytes([0xBE, 0x0B, 0, 0])
        for L in R['tiles']: buf += bytes(L)
        for O, B_ in R['objs']: buf += bytes(O) + bytes(B_)
        buf += bytes(R['hdr'])
    with gzip.open(level + '/Map.bin', 'wb') as f: f.write(bytes(buf))
    open(level + '/World.ini', 'w').write('[World]\nFormat=4\nName=T\nAuthor=T\n\n[x1000y1000]\nFlag=1\n\n')
    open(level + '/DefaultSavegame.ini', 'w').write('[Positions]\nX Map=1000\nY Map=1000\nX Pos=0\nY Pos=0\n[Powers]\n')
#            seed  A  B  bg music ambA ambB
write(src, {(1000, 1000): room(1, 5, 1, 1, 1, 3, 0), (1001, 1000): room(2, 7, 2, 9, 2, 0, 0),
            (1000, 1001): room(3, 3, 1, 2, 0, 0, 0), (1001, 1001): room(4, 1, 1, 3, 0, 0, 0)})
write(tgt, {(1000, 1000): room(5, 5, 1, 1, 2, 4, 0), (1001, 1000): room(6, 6, 3, 2, 0, 0, 0)})
print('merge scene written to', root)
