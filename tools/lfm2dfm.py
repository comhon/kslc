#!/usr/bin/env python3
"""lfm2dfm.py - keeps the Delphi form files (.dfm) and the Lazarus form files (.lfm) together.

Two sets of form files exist because the Lazarus IDE writes .lfm and the Delphi IDE .dfm:

* The .dfm of the forms that come from xoft's original sources are his original files (so that the
  history and `git blame` still point at them) with the few changes the .lfm has on top of them:
  TSpeedButton instead of TThinIcoButton, the controls and event handlers added since.
  The positions are the original ones: Lazarus measures the window frames, fonts and borders
  differently and writes slightly different numbers for the very same layout.
* The .dfm of the forms that were written in Lazarus (they have no original) are made from the .lfm
  by this script: the same text without the lines that Delphi does not know
      LCLVersion         written by Lazarus
      Font.Quality       does not exist in Delphi 7 and older
      BorderSpacing.*, ChildSizing.*, AnchorSide*.*    only the LCL has them (see LCL_ONLY)
  and with the case of Font.CharSet adjusted to what Delphi writes.

usage:
    lfm2dfm.py                 write the .dfm of the forms that have none yet
    lfm2dfm.py --force         write the .dfm of every form (replaces the original ones!)
    lfm2dfm.py --check         compare each .lfm with its .dfm, exit code 1 when they differ
                               (positions, sizes and the properties only one of them has are not compared;
                               the controls, their classes, event handlers and all other values are)
    lfm2dfm.py --sync          after editing a form in Lazarus: bring the existing .dfm up to date with the .lfm
                               and run --check. Changed values and event handlers are copied, controls that are
                               new in the .lfm are added (with their position), controls that are gone from the
                               .lfm are removed, so are the event handlers that are gone. A plain property that is
                               new in the .lfm is added, one that is only in the .dfm is kept and reported (it can be
                               one that only Delphi has). The positions and sizes of the controls that exist in both
                               stay as they are, and so do the form size and the properties only the .dfm has.
                               Forms that have no .dfm yet get one. Nothing is changed when everything agrees.
    lfm2dfm.py --verbose       with --sync: also list the properties that are only in the .dfm and were left alone
    lfm2dfm.py --alias A=B     the class A in the .dfm is the class B in the .lfm (can be given more than once);
                               TThinIcoButton=TSpeedButton is always known
    lfm2dfm.py file.lfm ...    limit the above to the given files
"""
import glob
import os
import re
import sys

LINE_PROPERTY = re.compile(r"^\s*([\w.]+)\s*=")
CHARSET = re.compile(r"^(\s*)Font\.CharSet(\s*=)")
STRING = re.compile(r"'((?:[^']|'')*)'")

# classes that the .lfm uses in place of the ones of the original .dfm
CLASS_ALIAS = {"TThinIcoButton": "TSpeedButton"}

# not compared by --check: layout, and what only one of the two IDEs writes
LAYOUT = re.compile(r"^(Left|Top|Width|Height|ClientWidth|ClientHeight|Align|Anchors|Position|Constraints\..*)$")
IDE_ONLY = re.compile(r"^(Font\.Charset|ParentColor|ParentBackground|DesignSize|PixelsPerInch|"
                     r"OldCreateOrder|TextHeight|(Horz|Vert)ScrollBar\.Page)$", re.IGNORECASE)
# properties that only the LCL has: never copied into a .dfm, and left out of the lines that are copied or
# converted, because the Delphi IDE refuses to load a form that has a property its component does not know.
# Add a name here when the Delphi IDE complains about one.
LCL_ONLY = re.compile(r"^(LCLVersion|Font\.Quality|BorderSpacing\..*|ChildSizing\..*|"
                      r"AnchorSide(Left|Top|Right|Bottom)\..*)$")


def dropped(line):
    """a line of the .lfm that is not written to a .dfm"""
    m = LINE_PROPERTY.match(line)
    return bool(m and LCL_ONLY.match(m.group(1)))


def skipped(k):
    """properties that are neither compared nor copied"""
    return bool(LAYOUT.match(k) or IDE_ONLY.match(k) or LCL_ONLY.match(k))


def escape_non_ascii(line):
    """'abc<non ascii>def' -> 'abc'#NNNN'def' (UTF-16 code units, the way Delphi writes them)"""
    if all(ord(c) < 128 for c in line):
        return line

    def one(m):
        text = m.group(1)
        if all(ord(c) < 128 for c in text):
            return m.group(0)
        out = []
        buf = ""
        for ch in text:
            if ord(ch) < 128:
                buf += ch
            else:
                if buf:
                    out.append("'" + buf + "'")
                    buf = ""
                data = ch.encode("utf-16-le")
                for i in range(0, len(data), 2):
                    out.append("#" + str(data[i] | (data[i + 1] << 8)))
        if buf:
            out.append("'" + buf + "'")
        return "".join(out)

    return STRING.sub(one, line)


def convert(text):
    out = []
    for line in text.replace("\r\n", "\n").split("\n"):
        if dropped(line):
            continue
        line = CHARSET.sub(r"\1Font.Charset\2", line)
        out.append(escape_non_ascii(line))
    while out and out[-1] == "":
        out.pop()
    return "\r\n".join(out) + "\r\n"


# ---------------------------------------------------------------------------------------------
# a small reader of the form text format, enough to compare two forms

HEADER = re.compile(r"^(object|inherited|inline)\s+(\w+)\s*(?::\s*(\w+))?\s*(\[\d+\])?\s*$")
PROPERTY = re.compile(r"^([\w.]+)\s*=\s*(.*)$")
TOKEN = re.compile(r"'((?:[^']|'')*)'|#(\d+)|(\+)")


class Obj(object):
    def __init__(self, name, cls, parent, kw="object", idx=""):
        self.name, self.cls, self.parent = name, cls, parent
        self.kw, self.idx = kw, idx                # object / inherited / inline, and the [n] of a form in a list
        self.props = {}
        self.children = []
        self.start = self.end = self.ins = 0   # line of the header, of the closing end, and after the last property
        self.props_pos = {}                    # property -> (first line, last line)

    def path(self):
        if self.parent is None or self.parent.parent is None:
            return self.name
        return self.parent.path() + "/" + self.name


def parse_form(lines):
    """list of lines (no line ends) -> pseudo root object; the forms are its children"""
    root = Obj("", "", None)
    cur = root
    i = 0
    while i < len(lines):
        s = lines[i].strip()
        m = HEADER.match(s)
        if m:
            o = Obj(m.group(2), m.group(3) or "", cur, m.group(1), m.group(4) or "")
            o.start, o.ins = i, i + 1
            cur.children.append(o)
            cur = o
        elif s == "end":
            if cur.parent is not None:
                cur.end = i
                cur = cur.parent
        else:
            m = PROPERTY.match(s)
            if m and cur is not root:
                first = i
                vals = [m.group(2)]
                if vals[0].startswith("("):
                    closing = lambda v: v.rstrip().endswith(")")
                elif vals[0].startswith("<"):
                    closing = lambda v: v.rstrip().endswith(">") and v.strip() != "<"
                elif vals[0].startswith("{"):
                    closing = lambda v: v.rstrip().endswith("}")
                else:
                    closing = lambda v: v.strip() != "" and not v.rstrip().endswith("+")
                while not closing(vals[-1]) and i + 1 < len(lines):
                    i += 1
                    vals.append(lines[i].strip())
                cur.props[m.group(1)] = " ".join(vals)
                cur.props_pos[m.group(1)] = (first, i)
                cur.ins = i + 1
        i += 1
    return root


def walk(o, out):
    for c in o.children:
        out[c.path()] = c
        walk(c, out)
    return out


def string_list(v):
    """( 'a' 'b' + 'c' ) -> ['a', 'bc'], None when it is not a list of strings"""
    v = v.strip()[1:-1]
    items, pos = [], 0
    joined = False     # a + was seen after the previous string
    adjacent = False   # the previous string ends right where this one starts: 'abc'#39'def'
    while pos < len(v):
        if v[pos] == " ":
            pos += 1
            adjacent = False
            continue
        m = TOKEN.match(v, pos)
        if not m:
            return None
        if m.group(3):
            joined = True
        else:
            text = m.group(1).replace("''", "'") if m.group(1) is not None else chr(int(m.group(2)))
            if (joined or adjacent) and items:
                items[-1] += text
            else:
                items.append(text)
            joined = False
        pos = m.end()
        adjacent = True
    return items


def value(v):
    """a comparable form of a property value"""
    v = v.strip()
    if v.startswith("("):
        items = string_list(v)
        if items is not None:
            return "(" + "|".join(items) + ")"
    if v.startswith(("'", "#")):
        text, pos = [], 0
        while pos < len(v):
            if v[pos] == " ":
                pos += 1
                continue
            m = TOKEN.match(v, pos)
            if not m:
                return v
            if m.group(1) is not None:
                text.append(m.group(1).replace("''", "'"))
            elif m.group(2) is not None:
                text.append(chr(int(m.group(2))))
            pos = m.end()
        return "".join(text)
    if v.startswith("[") and v.endswith("]"):
        return "[" + ", ".join(sorted(x.strip() for x in v[1:-1].split(",") if x.strip())) + "]"
    return v


def read_form(path, encoding):
    with open(path, "rb") as f:
        text = f.read().decode(encoding)
    return walk(parse_form(text.replace("\r", "").split("\n")), {})


def compare(lfm_path, dfm_path):
    """the differences between a .lfm and a .dfm as a list of texts"""
    lfm = read_form(lfm_path, "utf-8")
    dfm = read_form(dfm_path, "latin-1")
    out = []
    for p in sorted(set(lfm) | set(dfm)):
        if p not in dfm:
            out.append("control only in the .lfm: " + p)
            continue
        if p not in lfm:
            out.append("control only in the .dfm: " + p)
            continue
        a, b = lfm[p], dfm[p]
        if CLASS_ALIAS.get(b.cls, b.cls) != CLASS_ALIAS.get(a.cls, a.cls):
            out.append("%s: class %s in the .lfm, %s in the .dfm" % (p, a.cls, b.cls))
        for k in sorted(set(a.props) | set(b.props)):
            if skipped(k):
                continue
            if k in a.props and k in b.props:
                if value(a.props[k]) != value(b.props[k]):
                    out.append("%s.%s: %s in the .lfm, %s in the .dfm" % (p, k, a.props[k][:40], b.props[k][:40]))
            elif k in a.props or k.startswith("On"):
                # only in the .dfm is fine for a plain property: Delphi writes some that the LCL does not know
                # (BevelKind) and some that are defaults for Lazarus (Font.Style = []); an event has to be in both
                out.append("%s.%s only in the %s" % (p, k, ".lfm" if k in a.props else ".dfm"))
    return out


def read_form_lines(path, encoding):
    with open(path, "rb") as f:
        text = f.read().decode(encoding)
    lines = text.replace("\r", "").split("\n")
    if lines and lines[-1] == "":
        lines.pop()
    return lines, walk(parse_form(lines), {})


def convert_lines(lines):
    """the lines of the .lfm as they are written in a .dfm"""
    out = []
    for line in lines:
        if dropped(line):
            continue
        out.append(escape_non_ascii(CHARSET.sub(r"\1Font.Charset\2", line)))
    return out


def reindent(lines, shift):
    if shift > 0:
        return [" " * shift + x for x in lines]
    return [x[min(-shift, len(x) - len(x.lstrip())):] for x in lines] if shift < 0 else lines


def indent_of(line):
    return len(line) - len(line.lstrip())


def sync(lfm_path, dfm_path):
    """brings the text of the .dfm up to date with the .lfm, as compare() sees it; returns what was done"""
    lfm_lines, lfm = read_form_lines(lfm_path, "utf-8")
    dfm_lines, dfm = read_form_lines(dfm_path, "latin-1")
    edits = []    # (first line, line after the last replaced one, new lines, sequence number)
    done = []
    notes = []    # what was left alone and may need a look
    gone = []     # paths whose whole subtree is added or removed

    def inside(p):
        return any(p == g or p.startswith(g + "/") for g in gone)

    def add(first, after, lines):
        edits.append((first, after, lines, len(edits)))

    def property_lines(a, b, k):
        shift = indent_of(dfm_lines[b.start]) - indent_of(lfm_lines[a.start])
        first, last = a.props_pos[k]
        return convert_lines(reindent(lfm_lines[first:last + 1], shift))

    for p in sorted(set(lfm) & set(dfm)):
        if inside(p):
            continue
        a, b = lfm[p], dfm[p]
        if CLASS_ALIAS.get(b.cls, b.cls) != CLASS_ALIAS.get(a.cls, a.cls):
            line = dfm_lines[b.start]
            add(b.start, b.start + 1, [line[:indent_of(line)] + "%s %s: %s%s" % (b.kw, b.name, a.cls, b.idx)])
            done.append("%s: class %s -> %s" % (p, b.cls, a.cls))
        for k in a.props:
            if skipped(k):
                continue
            if k in b.props:
                if value(a.props[k]) != value(b.props[k]):
                    first, last = b.props_pos[k]
                    add(first, last + 1, property_lines(a, b, k))
                    done.append("%s.%s changed" % (p, k))
            else:
                add(b.ins, b.ins, property_lines(a, b, k))
                done.append("%s.%s added" % (p, k))
        for k in b.props:
            if k in a.props or skipped(k):
                continue
            if k.startswith("On"):
                first, last = b.props_pos[k]
                add(first, last + 1, [])
                done.append("%s.%s removed" % (p, k))
            else:
                # without knowing the component it cannot be told whether the property went back to its default
                # in Lazarus or whether it is one that only Delphi has, so it stays and is only reported
                notes.append("%s.%s is only in the .dfm, left as it is" % (p, k))
        # controls that are new in the .lfm, in the order of the .lfm, at the end of the parent
        for c in a.children:
            cp = p + "/" + c.name
            if cp not in dfm:
                shift = indent_of(dfm_lines[b.start]) - indent_of(lfm_lines[a.start])
                add(b.end, b.end, convert_lines(reindent(lfm_lines[c.start:c.end + 1], shift)))
                gone.append(cp)
                done.append("%s added" % cp)

    for p in sorted(set(dfm) - set(lfm)):
        if inside(p) or "/" not in p:
            continue
        add(dfm[p].start, dfm[p].end + 1, [])
        gone.append(p)
        done.append("%s removed" % p)

    # from the end of the file to the start, so that the line numbers stay valid; edits at the same
    # place keep their order (the later one is put in first, the earlier one before it)
    for first, after, lines, _ in sorted(edits, key=lambda e: (e[0], e[3]), reverse=True):
        dfm_lines[first:after] = lines
    if edits:
        with open(dfm_path, "wb") as f:
            f.write(("\r\n".join(dfm_lines) + "\r\n").encode("latin-1"))
    return done, notes


def main(argv):
    check = "--check" in argv
    force = "--force" in argv
    do_sync = "--sync" in argv
    files = []
    i = 0
    while i < len(argv):
        if argv[i] == "--alias" and i + 1 < len(argv) and "=" in argv[i + 1]:
            CLASS_ALIAS[argv[i + 1].split("=", 1)[0]] = argv[i + 1].split("=", 1)[1]
            i += 1
        elif not argv[i].startswith("--"):
            files.append(argv[i])
        i += 1
    here = os.path.dirname(os.path.abspath(__file__))
    root = os.path.dirname(here)
    if not files:
        files = sorted(glob.glob(os.path.join(root, "*.lfm")))
    bad = 0
    for lfm in files:
        dfm = os.path.splitext(lfm)[0] + ".dfm"
        name = os.path.basename(dfm)
        if check:
            if not os.path.exists(dfm):
                print("missing:", name)
                bad += 1
                continue
            diff = compare(lfm, dfm)
            for d in diff:
                print(name + ":", d)
            bad += len(diff)
        elif os.path.exists(dfm) and do_sync and not force:
            done, notes = sync(lfm, dfm)
            for what in done:
                print(name + ":", what)
            if "--verbose" in argv:
                for what in notes:
                    print(name + ": note:", what)
            diff = compare(lfm, dfm)
            for d in diff:
                print(name + ": still different:", d)
            bad += len(diff)
        elif os.path.exists(dfm) and not force:
            print("kept", name)
        else:
            with open(lfm, "rb") as f:
                text = f.read().decode("utf-8")
            with open(dfm, "wb") as f:
                f.write(convert(text).encode("latin-1"))
            print("wrote", name)
    if (check or do_sync) and not bad:
        print("the .lfm and .dfm files agree")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
