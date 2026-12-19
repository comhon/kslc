#!/usr/bin/env python3
"""Checks tests/KSGzTest (uKSFlate / uKSGz) against Python's zlib and gzip.

usage: check_gz.py <KSGzTest binary> <directory>

The directory holds real Map.bin files: *.gz (a Map.bin copied out of a level) and / or
*.knytt.bin (a level as downloaded from the Knytt Stories level archive, the Map.bin is taken out of it).
The files are not part of the repository (they are other people's levels).

1. every .gz file in the directory is unpacked by KSGzTest and by Python; the results must match
2. every unpacked file is packed by KSGzTest at levels 0, 1, 6 and 9; Python and `gzip -t` must read it
   back, the header must be the one the Knytt Stories tools write; the sizes are compared to zlib's
3. files made by Python in other shapes (all levels, file name in the header, several members, a
   trailing padding, no compression) are unpacked by KSGzTest
"""
import glob, gzip, io, os, random, struct, subprocess, sys, tempfile, zlib

tool, folder = sys.argv[1], sys.argv[2]
fails = 0
checks = 0


def check(cond, msg):
    global fails, checks
    checks += 1
    if not cond:
        fails += 1
        print("FAIL:", msg)


def run(*args):
    return subprocess.run([tool] + list(args), capture_output=True, timeout=300)


def kdecode(gz_bytes, tmp):
    src = os.path.join(tmp, "in.gz")
    dst = os.path.join(tmp, "out.raw")
    with open(src, "wb") as f:
        f.write(gz_bytes)
    if os.path.exists(dst):
        os.remove(dst)
    r = run("decode", src, dst)
    if r.returncode != 0:
        return None
    with open(dst, "rb") as f:
        return f.read()


def kencode(raw, level, tmp):
    src = os.path.join(tmp, "in.raw")
    dst = os.path.join(tmp, "out.gz")
    with open(src, "wb") as f:
        f.write(raw)
    if os.path.exists(dst):
        os.remove(dst)
    r = run("encode", str(level), src, dst)
    if r.returncode != 0:
        return None
    with open(dst, "rb") as f:
        return f.read()


def zlib_gz(raw, level):
    return gzip.compress(raw, compresslevel=level, mtime=0)


def map_from_knytt_bin(path):
    """Map.bin (gzip data) inside a .knytt.bin container: records "NF" + name + 0 + uint32 size + data.
    The first record only names the folder of the level, its number is a count of the files that is not reliable
    and no data follow it (libks, spindlymist's library, reads the container the same way)."""
    data = open(path, "rb").read()
    if data[:2] != b"NF":
        return None
    pos = data.index(b"\0", 2) + 5
    while pos + 2 <= len(data) and data[pos:pos + 2] == b"NF":
        end = data.index(b"\0", pos + 2)
        name = data[pos + 2:end]
        size = struct.unpack("<I", data[end + 1:end + 5])[0]
        blob = data[end + 5:end + 5 + size]
        if name == b"Map.bin":
            return blob if blob[:3] == b"\x1f\x8b\x08" else None
        pos = end + 5 + size
    return None


extract_dir = tempfile.mkdtemp(prefix="ksgz_maps_")
files = sorted(glob.glob(os.path.join(folder, "*.gz")))
for kb in sorted(glob.glob(os.path.join(folder, "*.knytt.bin"))):
    blob = map_from_knytt_bin(kb)
    if blob is None:
        print("no Map.bin in", kb)
        continue
    out = os.path.join(extract_dir, os.path.basename(kb)[:-len(".knytt.bin")] + ".gz")
    with open(out, "wb") as f:
        f.write(blob)
    files.append(out)
print("%d files" % len(files))
check(len(files) > 0, "there are Map.bin files to test")
rawdata = {}
tot_ours = {1: 0, 6: 0, 9: 0}
tot_z = {1: 0, 6: 0, 9: 0}
tot_orig = 0
with tempfile.TemporaryDirectory() as tmp:
    for path in files:
        name = os.path.basename(path)
        blob = open(path, "rb").read()
        expected = gzip.decompress(blob)
        rawdata[name] = expected
        got = kdecode(blob, tmp)
        check(got == expected, "decode " + name)
        tot_orig += len(blob)

        for level in (0, 1, 6, 9):
            enc = kencode(expected, level, tmp)
            check(enc is not None, "encode %s level %d" % (name, level))
            if enc is None:
                continue
            check(enc[:10] == bytes.fromhex("1f8b08000000000000" + "0b"), "header " + name)
            try:
                check(gzip.decompress(enc) == expected, "python reads our level %d of %s" % (level, name))
            except Exception as e:
                check(False, "python reads our level %d of %s: %s" % (level, name, e))
            p = os.path.join(tmp, "t.gz")
            open(p, "wb").write(enc)
            check(subprocess.run(["gzip", "-t", p], capture_output=True).returncode == 0, "gzip -t level %d %s" % (level, name))
            if level in tot_ours:
                tot_ours[level] += len(enc)
                tot_z[level] += len(zlib_gz(expected, level))
        # our own output through our own decoder, too
        check(kdecode(kencode(expected, 6, tmp), tmp) == expected, "self round trip " + name)

    print("sizes, total of all files: original %d" % tot_orig)
    for level in (1, 6, 9):
        print("  level %d: ours %d, zlib %d (%.1f %%)" % (level, tot_ours[level], tot_z[level], 100.0 * tot_ours[level] / max(1, tot_z[level])))
        check(tot_ours[level] <= tot_z[level] * 1.15, "level %d within 15 %% of zlib" % level)

    # --- gzip files made by Python in other shapes
    rnd = random.Random(7)
    samples = [b"", b"a", b"hello hello hello hello hello", bytes(rnd.getrandbits(8) for _ in range(5000)), b"Map.bin " * 3000]
    if rawdata:
        samples.append(next(iter(rawdata.values())))
    for si, raw in enumerate(samples):
        for level in range(0, 10):
            check(kdecode(zlib_gz(raw, level), tmp) == raw, "python level %d sample %d" % (level, si))
        # file name and comment in the header
        buf = io.BytesIO()
        with gzip.GzipFile(filename="Map.bin", mode="wb", fileobj=buf, mtime=12345) as g:
            g.write(raw)
        check(kdecode(buf.getvalue(), tmp) == raw, "FNAME header sample %d" % si)
        # two members
        both = zlib_gz(raw, 6) + zlib_gz(raw[::-1], 9)
        check(kdecode(both, tmp) == raw + raw[::-1], "two members sample %d" % si)
        # zero padding after the stream (tape archives do that)
        check(kdecode(zlib_gz(raw, 6) + b"\0" * 20, tmp) == raw, "padding sample %d" % si)
        # strategies the compressor can use: filtered, huffman only, rle, fixed
        for strat in (zlib.Z_FILTERED, zlib.Z_HUFFMAN_ONLY, zlib.Z_RLE, zlib.Z_FIXED):
            c = zlib.compressobj(6, zlib.DEFLATED, 31, 8, strat)
            data = c.compress(raw) + c.flush()
            check(kdecode(data, tmp) == raw, "strategy %d sample %d" % (strat, si))
        # a damaged copy must be refused
        if len(raw) > 100:
            g = bytearray(zlib_gz(raw, 6))
            g[len(g) // 2] ^= 0x10
            check(kdecode(bytes(g), tmp) is None, "damaged file refused, sample %d" % si)

print("%d checks, %d failures" % (checks, fails))
sys.exit(1 if fails else 0)
