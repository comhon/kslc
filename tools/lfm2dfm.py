#!/usr/bin/env python3
"""lfm2dfm.py - makes the Delphi form files (.dfm) from the Lazarus form files (.lfm).

The .lfm files are the master copies (that is what the Lazarus build reads). The forms use only
standard VCL components and the KSLC components, so the .dfm is the same text with the few
Lazarus-only lines left out:
    LCLVersion         written by Lazarus, Delphi does not know it
    Font.Quality       does not exist in Delphi 7 and older
and with the case of Font.CharSet adjusted to what Delphi writes.

usage:
    lfm2dfm.py                 convert every *.lfm in the folder of the repository
    lfm2dfm.py --check         only compare, exit code 1 when a .dfm is missing or not up to date
    lfm2dfm.py file.lfm ...    convert the given files
"""
import glob
import os
import re
import sys

DROP = re.compile(r"^\s*(LCLVersion|Font\.Quality)\s*=")
CHARSET = re.compile(r"^(\s*)Font\.CharSet(\s*=)")
STRING = re.compile(r"'((?:[^']|'')*)'")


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


def main(argv):
    check = "--check" in argv
    files = [a for a in argv if not a.startswith("--")]
    here = os.path.dirname(os.path.abspath(__file__))
    root = os.path.dirname(here)
    if not files:
        files = sorted(glob.glob(os.path.join(root, "*.lfm")))
    bad = 0
    for lfm in files:
        dfm = os.path.splitext(lfm)[0] + ".dfm"
        with open(lfm, "rb") as f:
            text = f.read().decode("utf-8")
        result = convert(text).encode("latin-1")
        if check:
            have = open(dfm, "rb").read() if os.path.exists(dfm) else None
            if have != result:
                print("out of date:", os.path.basename(dfm))
                bad += 1
        else:
            with open(dfm, "wb") as f:
                f.write(result)
            print("wrote", os.path.basename(dfm))
    return 1 if bad else 0


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
