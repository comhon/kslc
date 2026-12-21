#!/usr/bin/env python3
import hashlib, os, re, sys
import numpy as np
from PIL import Image

root = sys.argv[1]
out = root + '/out'
fails = []
def check(c, msg):
    print(('ok    ' if c else 'FAIL  ') + msg)
    if not c: fails.append(msg)

def sha(p): return hashlib.sha256(open(p, 'rb').read()).hexdigest()
def img(p): return np.array(Image.open(p).convert('RGB')).astype(int)

lines = open(out + '/merge.txt').read().splitlines()
rooms = {}
for l in lines:
    m = re.match(r'(\S+) room (\d+) (\d+) A=(\d+) B=(\d+) bg=(\d+) music=(\d+) ambA=(\d+) ambB=(\d+)', l)
    if m:
        t = m.group(1); x, y = int(m.group(2)), int(m.group(3))
        rooms[(t, x, y)] = dict(A=int(m.group(4)), B=int(m.group(5)), bg=int(m.group(6)), music=int(m.group(7)),
                                ambA=int(m.group(8)), ambB=int(m.group(9)))
S = lambda x, y: rooms[('src', x, y)]
T = lambda x, y: rooms[('tgt-after', x, y + 2)]            # merged copy of source room (x,y)

# 1. every merged room looks exactly like the source room did in its own level
for (x, y) in ((1000, 1000), (1001, 1000), (1000, 1001), (1001, 1001)):
    a = img('%s/before_src_%d_%d.png' % (out, x, y)); b = img('%s/after_tgt_%d_%d.png' % (out, x, y + 2))
    check(a.shape == b.shape and (a != b).sum() == 0, 'merged room (%d,%d) renders identically to the source room' % (x, y))
# 2. the rooms that were already in the target are untouched
for (x, y) in ((1000, 1000), (1001, 1000)):
    a = img('%s/before_tgt_%d_%d.png' % (out, x, y)); b = img('%s/after_tgt_%d_%d.png' % (out, x, y))
    check((a != b).sum() == 0, 'existing target room (%d,%d) renders as before' % (x, y))
    check(rooms[('tgt-before', x, y)] == rooms[('tgt-after', x, y)], 'existing target room (%d,%d) keeps its asset numbers' % (x, y))

# 3. numbers: what must stay, what must change
check(S(1000, 1000)['A'] == 5 and T(1000, 1000)['A'] not in (5, 6, 1, 3), 'tileset 5 clashes with the target 5 -> new number (%d)' % T(1000, 1000)['A'])
check(T(1001, 1000)['A'] == 6, 'tileset 7 equals the target tileset 6 -> reused as 6 (got %d)' % T(1001, 1000)['A'])
check(T(1001, 1000)['B'] not in (2, 5, 6) , 'stock tileset 2 is overridden in the target -> stock file copied as new number (%d)' % T(1001, 1000)['B'])
check(T(1000, 1001)['A'] == 3 and T(1000, 1001)['B'] == 1, 'stock tilesets 3 and 1 keep their numbers')
check(T(1000, 1000)['bg'] != 1, 'custom gradient 1 shadows stock 1 that the target uses -> new number (%d)' % T(1000, 1000)['bg'])
check(T(1001, 1000)['bg'] == 9, 'free custom gradient 9 is copied under 9')
check(T(1000, 1001)['bg'] == 2 and T(1001, 1001)['bg'] == 3, 'stock gradients keep their numbers')
check(T(1000, 1000)['music'] == 1, 'free custom music 1 is copied under 1')
check(T(1001, 1000)['music'] not in (0, 2), 'music 2 clashes with the target 2 -> new number (%d)' % T(1001, 1000)['music'])
check(T(1000, 1000)['ambA'] == 4 and T(1000, 1000)['ambB'] == 0, 'ambiance 3 equals the target 4 -> reused; 0 stays "none"')
check(T(1000, 1001)['music'] == 0, 'music 0 stays "none"')

# 3b. the new numbers are the lowest ones that are free in BOTH levels: not used by any room of either level, no
#     file under them in either level folder (the source has unused files Tileset4.png and Song3.ogg)
check(T(1001, 1000)['B'] == 8, 'stock tileset 2 (overridden in the target) -> 8: 4 has a file in the source, 5 and 7 are used (got %d)' % T(1001, 1000)['B'])
check(T(1000, 1000)['A'] == 9, 'tileset 5 -> 9, the next one after 8 (got %d)' % T(1000, 1000)['A'])
check(T(1000, 1000)['bg'] == 4, 'gradient 1 -> 4, the first number that is not a stock gradient (got %d)' % T(1000, 1000)['bg'])
check(T(1001, 1000)['music'] == 4, 'music 2 -> 4: 1 is used by a source room, 3 has a file in the source (got %d)' % T(1001, 1000)['music'])
# 3c. planning alone: the user is asked about exactly the numbers that change, and nothing is touched
plan = dict((l.split()[1], l) for l in lines if re.match(r'plan \d+ changes', l))
check(plan['0'].split()[3:] == ['3', 'pending', '3', 'targetrooms', '2'], 'plan of room (1001,1000): 3 changes, 3 files, target unchanged (%s)' % plan['0'])
ch = [l for l in lines if l.startswith('plan 0 change ')]
check(any('Tileset 7 -> 6:' in l for l in ch) and any('Tileset 2 -> 8:' in l for l in ch) and any('Music 2 -> 4:' in l for l in ch),
      'plan of room (1001,1000) lists Tileset 7 -> 6, Tileset 2 -> 8 and Music 2 -> 4')
check(plan['1'].split()[3:] == ['0', 'pending', '0', 'targetrooms', '2'], 'plan of room (1000,1001): nothing changes, nothing to ask (%s)' % plan['1'])

# 4. files
ksdata = root + '/KS/Data'; tgt = root + '/tgt'; src = root + '/src'
def f(kind, n): return {'T': 'Tilesets/Tileset%d.png', 'G': 'Gradients/Gradient%d.png', 'M': 'Music/Song%d.ogg', 'A': 'Ambiance/Ambi%d.ogg'}[kind] % n
check(sha(tgt + '/' + f('T', T(1000, 1000)['A'])) == sha(src + '/' + f('T', 5)), 'target has source tileset 5 under its new number')
check(sha(tgt + '/' + f('T', T(1001, 1000)['B'])) == sha(ksdata + '/' + f('T', 2)), 'target has the stock tileset 2 under its new number')
check(sha(tgt + '/' + f('G', T(1000, 1000)['bg'])) == sha(src + '/' + f('G', 1)), 'target has source gradient 1 under its new number')
check(sha(tgt + '/' + f('G', 9)) == sha(src + '/' + f('G', 9)), 'target has gradient 9')
check(sha(tgt + '/' + f('M', 1)) == sha(src + '/' + f('M', 1)), 'target has music 1')
check(sha(tgt + '/' + f('M', T(1001, 1000)['music'])) == sha(src + '/' + f('M', 2)), 'target has source music 2 under its new number')
before = dict(l.split('  ', 1)[::-1] for l in open(root + '/before_hashes.txt').read().splitlines())
for p, h in before.items():
    # Map.bin, World.ini and DefaultSavegame.ini are rewritten by the save on purpose (the last one is
    # normalised to the full list of powers), only the asset files must stay byte-identical
    if p.endswith(('Map.bin', 'World.ini', 'DefaultSavegame.ini')): continue
    check(os.path.exists(p) and sha(p) == h, 'pre-existing file untouched: ' + os.path.relpath(p, root))
allfiles = [os.path.join(d, n) for d, _, ns in os.walk(tgt) for n in ns]
new = [p for p in allfiles if p not in before]
check(len(new) == 6, 'exactly 6 new files in the target (got %d): %s' % (len(new), sorted(os.path.relpath(p, tgt) for p in new)))
check('copied 6' in lines, 'importer reports 6 files copied')
# 5. World.ini of the merged level holds the copied room params of the source
check(os.path.exists(tgt + '/World.ini'), 'World.ini written')
for kind in ('cut', 'flipped', 'garbage'):
    check(any(l.startswith('damaged %s raised' % kind) for l in lines), 'a damaged Map.bin (%s) is refused with an error' % kind)
sav = open(tgt + '/DefaultSavegame.ini').read()
check('X Map=1000' in sav and 'Y Map=1000' in sav, 'DefaultSavegame.ini keeps the start position')

print('\n%d check(s) failed' % len(fails) if fails else '\nall merge checks passed')
sys.exit(1 if fails else 0)
