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
  and with the case of Font.CharSet adjusted to what Delphi writes.

usage:
    lfm2dfm.py                 write the .dfm of the forms that have none yet
    lfm2dfm.py --force         write the .dfm of every form (replaces the original ones!)
    lfm2dfm.py --check         compare each .lfm with its .dfm, exit code 1 when they differ
                               (positions, sizes and the properties only one of them has are not compared;
                               the controls, their classes, event handlers and all other values are)
    lfm2dfm.py file.lfm ...    limit the above to the given files
"""
import glob
import os
import re
import sys

DROP = re.compile(r"^\s*(LCLVersion|Font\.Quality)\s*=")
CHARSET = re.compile(r"^(\s*)Font\.CharSet(\s*=)")
STRING = re.compile(r"'((?:[^']|'')*)'")

# classes that the .lfm uses in place of the ones of the original .dfm
CLASS_ALIAS = {"TThinIcoButton": "TSpeedButton"}

# not compared by --check: layout, and what only one of the two IDEs writes
LAYOUT = re.compile(r"^(Left|Top|Width|Height|ClientWidth|ClientHeight|Align|Anchors|Position|"
                    r"BorderSpacing\..*|Constraints\..*)$")
IDE_ONLY = re.compile(r"^(LCLVersion|Font\.(Quality|Charset)|ParentColor|ParentBackground|DesignSize|PixelsPerInch|"
                      r"OldCreateOrder|TextHeight)$", re.IGNORECASE)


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
        if DROP.match(line):
            continue
        line = CHARSET.sub(r"\1Font.Charset\2", line)
        out.append(escape_non_ascii(line))
    while out and out[-1] == "":
        out.pop()
    return "\r\n".join(out) + "\r\n"


# ---------------------------------------------------------------------------------------------
# a small reader of the form text format, enough to compare two forms

HEADER = re.compile(r"^(object|inherited|inline)\s+(\w+)\s*(?::\s*(\w+))?\s*(?:\[\d+\])?\s*$")
PROPERTY = re.compile(r"^([\w.]+)\s*=\s*(.*)$")
TOKEN = re.compile(r"'((?:[^']|'')*)'|#(\d+)|(\+)")


class Obj(object):
    def __init__(self, name, cls, parent):
        self.name, self.cls, self.parent = name, cls, parent
        self.props = {}
        self.children = []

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
            o = Obj(m.group(2), m.group(3) or "", cur)
            cur.children.append(o)
            cur = o
        elif s == "end":
            if cur.parent is not None:
                cur = cur.parent
        else:
            m = PROPERTY.match(s)
            if m and cur is not root:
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
            if LAYOUT.match(k) or IDE_ONLY.match(k):
                continue
            is_event = k.startswith("On")
            if k in a.props and k in b.props:
                if value(a.props[k]) != value(b.props[k]):
                    out.append("%s.%s: %s in the .lfm, %s in the .dfm" % (p, k, a.props[k][:40], b.props[k][:40]))
            elif is_event:
                out.append("%s.%s only in the %s" % (p, k, ".lfm" if k in a.props else ".dfm"))
    return out


def main(argv):
    check = "--check" in argv
    force = "--force" in argv
    files = [a for a in argv if not a.startswith("--")]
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
        elif os.path.exists(dfm) and not force:
            print("kept", name)
        else:
            with open(lfm, "rb") as f:
                text = f.read().decode("utf-8")
            with open(dfm, "wb") as f:
                f.write(convert(text).encode("latin-1"))
            print("wrote", name)
    if check and not bad:
        print("the .lfm and .dfm files agree")
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
