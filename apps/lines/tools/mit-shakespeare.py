#!/usr/bin/env python3
"""Converts a play from the MIT Shakespeare site (shakespeare.mit.edu, "Entire play" pages, public
domain) into the lines app's script format:

    # Title
    ## ACT I
    ### SCENE I. Elsinore. A platform before the castle.
    (Enter BERNARDO and FRANCISCO)

    BERNARDO: Who's there?

    FRANCISCO: Nay, answer me: stand, and unfold yourself.

    CORNELIUS & VOLTIMAND: In that and all things will we show our duty.

Usage: mit-shakespeare.py <entire-play.html> <title> > <id>.txt
"""
import html, re, sys

src = open(sys.argv[1], encoding="iso-8859-1").read()
title = sys.argv[2]
out = [f"# {title}", ""]

def text(fragment):
    return html.unescape(re.sub(r"<[^>]+>", "", fragment)).strip()

token = re.compile(
    r"<h3>(?P<h3>[^<]*)</h3>"
    r"|<A NAME=speech\d+><b>(?P<together>[^<]*)</b></a>(?=\s*<A NAME=speech)"
    r"|<A NAME=speech\d+><b>(?P<who>[^<]*)</b></a>\s*<blockquote>(?P<speech>.*?)</blockquote>"
    r"|<p><blockquote>\s*<i>(?P<dir1>.*?)</i>\s*</blockquote>"
    r"|<p><i>(?P<dir2>.*?)</i></p>",
    re.S | re.I,
)
# A name with no lines of its own speaks the next speech with that speaker ("A & B: ...").
together = []
for m in token.finditer(src):
    if m.group("together"):
        together.append(text(m.group("together")).upper().rstrip(":").strip())
    elif m.group("h3"):
        h = text(m.group("h3"))
        out += [("## " if h.upper().startswith("ACT") else "### ") + h, ""]
    elif m.group("who"):
        who = " & ".join(together + [text(m.group("who")).upper().rstrip(":").strip()])
        together = []
        lines = []
        for part in re.split(r"<br>|<p>|</p>", m.group("speech"), flags=re.I):
            t = text(part)
            if not t:
                continue
            if re.search(r"<i>", part, re.I) and not re.search(r"<A NAME=\d", part, re.I):
                lines.append(f"({t})")
            else:
                lines.append(t)
        if lines:
            out += [f"{who}: {lines[0]}", *lines[1:], ""]
    else:
        d = text(m.group("dir1") or m.group("dir2"))
        if d:
            out += [f"({d})", ""]

sys.stdout.write("\n".join(out).rstrip() + "\n")
