#!/usr/bin/env python3
"""Checks tests/maprt/MapRT (TKSLevel.LoadTiles and SaveTiles) on Map.bin files.

usage: check_maprt.py <MapRT binary> [directory with real levels]

Map.bin is a gzip file of entries "<name> 0 <uint32 length> <data>"; a room is named x<X>y<Y> and has 3006 bytes.
The reader has to follow the length of every entry (the format as libks, spindlymist's library, reads it):
an entry that is not a room, or a room that is shorter than 3006 bytes, is skipped and the bytes after the 3006th
of a longer room are dropped, the rooms around them have to come through unharmed. A file that is cut short is refused.

1. made up files: the rooms that survive must be saved in the order they came, as entries of 3006 bytes
2. the sections of the rooms in World.ini (the positions can be negative or long) reach their rooms
3. real levels (*.gz Map.bin files and *.knytt.bin levels in the directory): saved byte for byte as they were
"""
import glob, gzip, os, random, struct, subprocess, sys, tempfile

tool = sys.argv[1]
folder = sys.argv[2] if len(sys.argv) > 2 else None
fails = 0
checks = 0
ROOM = 3006


def check(cond, msg):
    global fails, checks
    checks += 1
    if not cond:
        fails += 1
        print("FAIL:", msg)


rnd = random.Random(2024)


def room_data():
    return bytes(rnd.getrandbits(8) for _ in range(ROOM))


def entry(name, data, length=None):
    if length is None:
        length = len(data)
    return name.encode("cp1252") + b"\0" + struct.pack("<I", length) + data


def run_tool(raw, tmp, gz=True):
    """-> (exit code, output of the tool, saved raw data or None)"""
    src = os.path.join(tmp, "in.bin")
    dst = os.path.join(tmp, "out.bin")
    with open(src, "wb") as f:
        f.write(gzip.compress(raw, mtime=0) if gz else raw)
    if os.path.exists(dst):
        os.remove(dst)
    r = subprocess.run([tool, src, dst], capture_output=True, timeout=120)
    saved = gzip.decompress(open(dst, "rb").read()) if r.returncode == 0 and os.path.exists(dst) else None
    return r.returncode, r.stdout.decode(errors="replace").strip(), saved


def walk_knytt_bin(data):
    """the records of a .knytt.bin: "NF" + name + 0 + uint32 size + data. The first record only names the folder of the
    level; its number is a count of the files that is not reliable, and no data follow it."""
    assert data[:2] == b"NF"
    pos = data.index(b"\0", 2) + 5
    while pos < len(data):
        assert data[pos:pos + 2] == b"NF", "record signature at %d" % pos
        end = data.index(b"\0", pos + 2)
        name = data[pos + 2:end].decode("cp1252")
        size = struct.unpack_from("<I", data, end + 1)[0]
        yield name, data[end + 5:end + 5 + size]
        pos = end + 5 + size


with tempfile.TemporaryDirectory() as tmp:
    a, b, c, d, e = room_data(), room_data(), room_data(), room_data(), room_data()

    def expect_rooms(label, raw, kept):
        """the file is loaded and saved with the rooms in kept (a list of entries) only"""
        code, out, saved = run_tool(raw, tmp)
        want = b"".join(kept)
        check(code == 0, "%s: loaded (exit code %d: %s)" % (label, code, out))
        check(saved == want, "%s: saved the rooms that were expected" % label)
        check(out == "rooms=%d" % len(kept), "%s: %d rooms, the tool says '%s'" % (label, len(kept), out))

    def expect_refused(label, raw):
        code, out, saved = run_tool(raw, tmp)
        check(code == 3 and out.startswith("ERROR: "), "%s: refused (exit code %d: %s)" % (label, code, out))

    ra, rb, rc = entry("x1000y1000", a), entry("x1001y1000", b), entry("x1000y999", c)

    # --- good files
    expect_rooms("no rooms", b"", [])
    expect_rooms("three rooms", ra + rb + rc, [ra, rb, rc])
    neg = [entry("x-5y3", a), entry("x1000y-1", b), entry("x-12y-1234", c), entry("x123456y7", d), entry("x0y0", e)]
    expect_rooms("negative and long positions", b"".join(neg), neg)
    expect_rooms("the same position twice", ra + ra, [ra, ra])

    # --- entries that are not rooms
    for label, junk in (
        ("empty name, 3006 bytes", entry("", room_data())),
        ("empty name, 17 bytes", entry("", b"0123456789abcdefg")),
        ("empty data", entry("x5y5", b"")),
        ("name 'garbage'", entry("garbage", room_data())),
        ("fractional position", entry("x1.5y2", room_data())),
        ("no y", entry("x15", room_data())),
        ("no x", entry("y15", room_data())),
        ("no number after x", entry("xy5", room_data())),
        ("no number after y", entry("x5y", room_data())),
        ("two y", entry("x1y2y3", room_data())),
        ("minus inside a number", entry("x1-2y3", room_data())),
        ("a minus alone", entry("x-y3", room_data())),
        ("text behind the position", entry("x5y6z", room_data())),
        ("big entry (more than the skipping buffer)", entry("Thumbs", bytes(100000))),
    ):
        expect_rooms("junk first: " + label, junk + ra + rb, [ra, rb])
        expect_rooms("junk between: " + label, ra + junk + rb, [ra, rb])
        expect_rooms("junk last: " + label, ra + rb + junk, [ra, rb])

    # --- rooms that are not 3006 bytes long
    for label, bad in (
        ("100 bytes", entry("x7y7", bytes(100))),
        ("3005 bytes", entry("x7y7", room_data()[:-1])),
    ):
        expect_rooms("short room, " + label, ra + bad + rb, [ra, rb])
    for extra in (1, 4, 5000, 70000):
        longer = room_data() + bytes(rnd.getrandbits(8) for _ in range(extra))
        kept = entry("x7y7", longer[:ROOM])
        expect_rooms("room with %d extra bytes" % extra, ra + entry("x7y7", longer) + rb, [ra, kept, rb])

    # --- files that are cut short
    full = ra + rb + rc
    for cut in (1, 5, ROOM // 2, ROOM + 6):
        expect_refused("cut %d bytes before the end" % cut, full[:-cut])
    expect_refused("cut inside a header", ra + b"x10")
    expect_refused("cut inside the length", ra + b"x10y10\0\xbe\x0b")
    expect_refused("cut inside an entry that is skipped", ra + entry("", bytes(50), 100))
    expect_refused("a length much longer than the file", ra + entry("x2y2", bytes(50), 4000000000))
    expect_refused("a name that does not end", ra + b"x1000y" + b"1" * 600)
    # a Map.bin that is not compressed is read as it is, as gzread of zlib does it (libks has parse_map_uncompressed for it)
    code, out, saved = run_tool(full, tmp, gz=False)
    check(code == 0 and saved == full, "a Map.bin that is not compressed is read as it is (exit code %d: %s)" % (code, out))
    expect_refused("not a Map.bin at all", b"\x1f\x8b\x08\x00garbage that is not gzip data")

    # --- World.ini: the sections of the rooms
    rooms = [("1000", "1000"), ("-5", "3"), ("-12", "-1234"), ("123456", "7"), ("1001", "1000"), ("0", "-1")]
    ini = "[World]\nName=Test\n"
    lines = {}
    for i, (x, y) in enumerate(rooms):
        lines[(x, y)] = i % 3 + 1
        ini += "[x%sy%s]\n" % (x, y) + "".join("K%d=%d\n" % (j, j) for j in range(lines[(x, y)]))
    with open(os.path.join(tmp, "World.ini"), "w") as f:
        f.write(ini)
    code, out, saved = run_tool(b"".join(entry("x%sy%s" % xy, room_data()) for xy in rooms), tmp)
    got = dict((l.split("=")[0], int(l.split("=")[1])) for l in out.splitlines() if l.startswith("params "))
    check(code == 0, "World.ini: loaded (exit code %d: %s)" % (code, out))
    for (x, y), n in lines.items():
        check(got.get("params x%sy%s" % (x, y)) == n, "World.ini: room x%sy%s has %d lines, the tool says %s" % (x, y, n, got.get("params x%sy%s" % (x, y))))
    os.remove(os.path.join(tmp, "World.ini"))

    # --- real levels
    if folder:
        files = sorted(glob.glob(os.path.join(folder, "*.gz")))
        blobs = [(os.path.basename(p), open(p, "rb").read()) for p in files]
        for p in sorted(glob.glob(os.path.join(folder, "*.knytt.bin"))):
            for name, data in walk_knytt_bin(open(p, "rb").read()):
                if name == "Map.bin":
                    blobs.append((os.path.basename(p), data))
        check(len(blobs) > 0, "there are real levels in " + folder)
        for name, blob in blobs:
            raw = gzip.decompress(blob)
            code, out, saved = run_tool(raw, tmp)
            check(code == 0, "real level %s loaded (%s)" % (name, out))
            check(saved == raw, "real level %s comes back byte for byte" % name)
        print("%d real levels" % len(blobs))

print("%d checks, %d failed" % (checks, fails))
sys.exit(1 if fails else 0)
