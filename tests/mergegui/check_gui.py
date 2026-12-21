#!/usr/bin/env python3
"""Checks what tests/mergegui/run.sh did: the log of the dialogs and the merged level on disk."""
import gzip, hashlib, os, re, sys

root, mode = sys.argv[1], sys.argv[2]
log = open(root + '/out/gui.txt').read().splitlines()
tgt = root + '/KS/Worlds/Tgt'
fails = []
def check(c, msg):
    print(('ok    ' if c else 'FAIL  ') + msg)
    if not c: fails.append(msg)
def sha(p): return hashlib.sha256(open(p, 'rb').read()).hexdigest()

def rooms(level):
    raw = gzip.open(level + '/Map.bin').read(); i = 0; out = {}
    while i < len(raw):
        j = raw.index(b'\0', i); name = raw[i:j].decode(); n = int.from_bytes(raw[j+1:j+5], 'little')
        m = re.fullmatch(r'x(-?\d+)y(-?\d+)', name)
        data = raw[j+5:j+5+n]; i = j + 5 + n
        if m: out[(int(m.group(1)), int(m.group(2)))] = dict(zip(('A', 'B', 'ambA', 'ambB', 'music', 'bg'), data[3000:3006]))
    return out

check('finished' in log and not any(l.startswith(('EXCEPTION', 'TIMEOUT')) for l in log), 'the merger ran to the end without an exception')
check(any(l.startswith('level list: chose') for l in log), 'the level to merge was chosen in the level list')
dlg = [l for l in log if l.startswith('dialog: source rooms')]
check(len(dlg) == 1 and 'target rooms 2' in dlg[0] and 'visible=True checked=True' in dlg[0], 'merge dialog: 4 + 2 rooms, "Import assets" visible and on (%s)' % (dlg[0] if dlg else '-'))
shots = [f for f in os.listdir(root + '/out') if f.endswith('.png')]
check(any('merge-dialog-preview' in f for f in shots) and any('merge-dialog.png' in f for f in shots), 'screenshots of the merge dialog and its room preview taken')
# both maps of the dialog must paint: blue grid, and the light blue cells of the rooms (the source map used to stay
# empty under the LCL, because a 32 bit bitmap whose width is a multiple of 8 is not drawn there)
try:
    import numpy as np
    from PIL import Image
    shot = [f for f in os.listdir(root + '/out') if f.endswith('-merge-dialog.png')][0]
    im = Image.open(root + '/out/' + shot).convert('RGB')
    def count(rect, col):
        x, y, w, h = rect
        a = np.array(im.crop((x, y, x + w, y + h)))
        return int((a == col).all(axis=2).sum()), w * h
    for side, expect in (('left', 4 * 49), ('right', 2 * 49)):
        rect = [tuple(int(v) for v in l.split(': ')[1].split(',')) for l in log if l.startswith(side + ' map screen rect')][0]
        grid, total = count(rect, (0x3a, 0x66, 0x87))
        cells, _ = count(rect, (0xab, 0xc7, 0xf3))
        check(grid > total // 2, '%s map is painted (%d%% blue grid)' % (side, 100 * grid // total))
        check(cells >= expect, '%s map shows its rooms (%d light blue pixels, at least %d)' % (side, cells, expect))
except ImportError:
    print('      (no Pillow: the maps were not looked at)')
other = [l for l in log if l.startswith('other window')]
print('      other windows seen:', other)

changes = [l for l in log if l.startswith('plan change: ')]
if mode == 'noimport':
    check(not changes and not any(l.startswith('plan answer') for l in log), 'assets off: no question is asked')
else:
    asked = len([l for l in log if l.startswith('plan answer')])        # in mode "back" the same question comes twice
    check(len(changes) == 6 * asked, 'the question lists the 6 changed numbers each time it is asked (%d lines, asked %d times)' % (len(changes), asked))
    for want in ('Tileset 2 -> 8', 'Tileset 5 -> 9', 'Tileset 7 -> 6', 'Gradient 1 -> 4', 'Music 2 -> 4', 'Ambiance 3 -> 4'):
        check(any(want + ':' in l for l in changes), 'question lists ' + want)
    check(any(l == 'plan files: 6 file(s) will be copied into the target level when it is saved.' for l in log), 'question says 6 files will be copied')
    answers = [l for l in log if l.startswith('plan answer')]
    if mode == 'back':
        check(answers == ['plan answer: Back', 'plan answer: Renumber and copy'], 'first "Back", then "Renumber and copy" (%s)' % answers)
        pressed = [l for l in log if l.startswith('dialog: OK pressed')]
        check(len(pressed) == 2 and pressed[1].endswith('target rooms now 2'), 'after "Back" the target level is unchanged and the dialog is still there (%s)' % pressed)
    else:
        check(answers == ['plan answer: Renumber and copy'], 'confirmed once (%s)' % answers)

# the level on disk
R = rooms(tgt)
oy = int(re.search(r'offset (-?\d+),(-?\d+)', dlg[0]).group(2)) if dlg else None
check(len(R) == 6, 'target Map.bin has 6 rooms (%d)' % len(R))
want = {(1000, 1000): (5, 1, 1, 1, 3), (1001, 1000): (7, 2, 9, 2, 0), (1000, 1001): (3, 1, 2, 0, 0), (1001, 1001): (1, 1, 3, 0, 0)}   # A B bg music ambA
if mode != 'noimport':
    want = {(1000, 1000): (9, 1, 4, 1, 4), (1001, 1000): (6, 8, 9, 4, 0), (1000, 1001): (3, 1, 2, 0, 0), (1001, 1001): (1, 1, 3, 0, 0)}
for (x, y), (A, B, bg, music, ambA) in want.items():
    r = R.get((x, y + oy))
    check(r is not None and (r['A'], r['B'], r['bg'], r['music'], r['ambA']) == (A, B, bg, music, ambA),
          'merged room (%d,%d): tileset A/B %d/%d gradient %d music %d ambiance %d' % (x, y + oy, A, B, bg, music, ambA))
before = R.get((1000, 1000)); check(before is not None and before['A'] == 5 and before['music'] == 2, 'the target\'s own room (1000,1000) is untouched')
files = sorted(os.path.relpath(os.path.join(d, n), tgt) for d, _, ns in os.walk(tgt) for n in ns if not re.fullmatch(r'(Map|World)M?\d*\.(bin|ini)', n) and n != 'DefaultSavegame.ini')
old = ['Ambiance/Ambi4.ogg', 'Music/Song2.ogg', 'Tilesets/Tileset2.png', 'Tilesets/Tileset5.png', 'Tilesets/Tileset6.png']
if mode == 'noimport':
    check(files == old, 'no asset file was copied (%s)' % files)
else:
    check(files == sorted(old + ['Gradients/Gradient4.png', 'Gradients/Gradient9.png', 'Music/Song1.ogg', 'Music/Song4.ogg', 'Tilesets/Tileset8.png', 'Tilesets/Tileset9.png']),
          'the 6 asset files were copied (%s)' % files)
    src = root + '/src'
    check(sha(tgt + '/Tilesets/Tileset9.png') == sha(src + '/Tilesets/Tileset5.png') and sha(tgt + '/Music/Song4.ogg') == sha(src + '/Music/Song2.ogg'),
          'new files hold the source tileset 5 and music 2')
bk = [f for f in os.listdir(tgt) if re.fullmatch(r'MapM\d+\.bin', f)]
check(len(bk) == 1, 'one backup of Map.bin was made (%s)' % bk)
print('\n%d check(s) failed' % len(fails) if fails else '\nall GUI checks passed')
sys.exit(1 if fails else 0)
