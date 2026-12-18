import sys, numpy as np
from PIL import Image
root = sys.argv[1]
ok = True
for name in ('plain', 'neigh', 'blend'):
    got = np.array(Image.open('%s/got_%s.png' % (root, name)).convert('RGB')).astype(int)
    exp = np.array(Image.open('%s/expected/%s.png' % (root, name)).convert('RGB')).astype(int)
    if got.shape != exp.shape:
        print(name, 'SHAPE MISMATCH', got.shape, exp.shape); ok = False; continue
    d = np.abs(got - exp).max(axis=2)
    mask = np.ones(d.shape, bool)
    if name != 'plain':                       # four frame corners show the form colour
        for (y0, y1, x0, x1) in ((0, 24, 0, 24), (0, 24, 626, 650), (266, 290, 0, 24), (266, 290, 626, 650)):
            mask[y0:y1, x0:x1] = False
    dm = d[mask]
    print('%-6s max diff %d, pixels off by >1: %d of %d' % (name, dm.max(), (dm > 1).sum(), dm.size))
    if (dm > 1).any():
        ys, xs = np.where((d > 1) & mask); print('   first bad at', list(zip(xs[:5], ys[:5])))
        ok = False
a = np.array(Image.open(root + '/got_neigh.png').convert('RGB')).astype(int)
b = np.array(Image.open(root + '/got_blend.png').convert('RGB')).astype(int)
print('neigh vs blend differ in', (np.abs(a - b).max(axis=2) > 0).sum(), 'pixels (must be > 0)')
sys.exit(0 if ok else 1)
