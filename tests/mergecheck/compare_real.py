#!/usr/bin/env python3
"""Looks at what real_levels.sh did: renders before and after, the plan of the importer, the files copied."""
import hashlib, os, re, sys
import numpy as np
from PIL import Image

root = sys.argv[1]
out = root + '/out'
lines = open(out + '/merge.txt').read().splitlines()
fails = []
def check(c, msg):
    print(('ok    ' if c else 'FAIL  ') + msg)
    if not c: fails.append(msg)
def img(p): return np.array(Image.open(p).convert('RGB')).astype(int)
def sha(p): return hashlib.sha256(open(p, 'rb').read()).hexdigest()

ox, oy = [int(v) for v in next(l for l in lines if l.startswith('offset ')).split()[1:]]
src = [tuple(int(v) for v in l.split()[2:4]) for l in lines if l.startswith('src room ')]
tgt = [tuple(int(v) for v in l.split()[2:4]) for l in lines if l.startswith('tgt-before room ')]
print('source rooms %d, target rooms %d, offset %d,%d' % (len(src), len(tgt), ox, oy))

changes = [l for l in lines if l.startswith('report ') and ' -> ' in l]
print('assets whose number changed: %d' % len(changes))
for l in changes: print('      ' + l[len('report '):])
print('files copied: %s' % next(l for l in lines if l.startswith('copied ')))

bad = [(x, y) for (x, y) in src
       if (a := img('%s/before_src_%d_%d.png' % (out, x, y))).shape != (b := img('%s/after_tgt_%d_%d.png' % (out, x + ox, y + oy))).shape or (a != b).any()]
check(not bad, 'all %d merged rooms render exactly like in the source level %s' % (len(src), bad[:5] if bad else ''))
bad = [(x, y) for (x, y) in tgt if (img('%s/before_tgt_%d_%d.png' % (out, x, y)) != img('%s/after_tgt_%d_%d.png' % (out, x, y))).any()]
check(not bad, 'all %d rooms that were in the target render as before %s' % (len(tgt), bad[:5] if bad else ''))
before = dict(l.split('  ', 1)[::-1] for l in open(root + '/before_hashes.txt').read().splitlines())
bad = [p for p, h in before.items() if not p.endswith(('Map.bin', 'World.ini', 'DefaultSavegame.ini')) and (not os.path.exists(p) or sha(p) != h)]
check(not bad, 'every asset file the target had is byte-identical afterwards %s' % bad[:5])
print('\n%d check(s) failed' % len(fails) if fails else '\nall checks passed')
sys.exit(1 if fails else 0)
