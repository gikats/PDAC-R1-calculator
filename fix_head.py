#!/usr/bin/env python3
"""
Rewrite the <head> of the page that shinylive generates.

shinylive produces _site/index.html with its own <title> and its own
favicon link. Appending our links after theirs does not work: the
browser keeps the first icon it is handed. So every icon, manifest and
theme-color tag is removed first, and our block is inserted directly
after <head>, before anything else can claim the tab.

Run from the repository root, after shinylive::export("app", "_site").
"""

import re
import sys
from pathlib import Path

PAGE = Path("_site/index.html")

TITLE = "PDAC R1 - Katsaros"

HEAD_BLOCK = """
<title>PDAC R1 - Katsaros</title>
<link rel="icon" type="image/svg+xml" href="favicon.svg">
<link rel="alternate icon" type="image/x-icon" href="favicon.ico">
<link rel="apple-touch-icon" href="apple-touch-icon.png">
<link rel="manifest" href="manifest.webmanifest">
<meta name="theme-color" content="#20283A">
<meta name="apple-mobile-web-app-capable" content="yes">
<meta name="apple-mobile-web-app-title" content="PDAC R1">
"""

if not PAGE.exists():
    sys.exit("fix_head.py: %s not found - did shinylive export run?" % PAGE)

html = PAGE.read_text(encoding="utf-8")
before = html

# 1. every <title>, wherever shinylive put it
html = re.sub(r"<title\b[^>]*>.*?</title>", "", html,
              flags=re.IGNORECASE | re.DOTALL)

# 2. every icon-ish or manifest <link>, whatever the quoting
html = re.sub(
    r"<link\b[^>]*\brel\s*=\s*[\"'][^\"']*"
    r"(?:icon|manifest|mask-icon)[^\"']*[\"'][^>]*>",
    "", html, flags=re.IGNORECASE)

# 3. theme-color, so the phone browser bar matches the masthead
html = re.sub(
    r"<meta\b[^>]*\bname\s*=\s*[\"']theme-color[\"'][^>]*>",
    "", html, flags=re.IGNORECASE)

# 4. put ours at the top of <head>, but after the charset declaration,
#    which the standard wants early in the document
match = re.search(r"<head\b[^>]*>", html, flags=re.IGNORECASE)
if not match:
    sys.exit("fix_head.py: no <head> in the generated page")
at = match.end()

charset = re.compile(r"\s*<meta\b[^>]*\bcharset\b[^>]*>", re.IGNORECASE)
found = charset.match(html, at)
if found:
    at = found.end()

html = html[:at] + HEAD_BLOCK + html[at:]

# 5. our loading screen, directly after <body>, on top of shinylive's own
mark = re.search(r'\bd="([^"]+)"',
                 Path("app/www/mark.svg").read_text(encoding="utf-8"))
if not mark:
    sys.exit("fix_head.py: no outline found in app/www/mark.svg")
loading = Path("loading.html").read_text(encoding="utf-8")
loading = loading.replace("MARK_PATH", mark.group(1))

body = re.search(r"<body\b[^>]*>", html, flags=re.IGNORECASE)
if not body:
    sys.exit("fix_head.py: no <body> in the page")
html = html[:body.end()] + "\n" + loading + html[body.end():]

PAGE.write_text(html, encoding="utf-8")

# ---- report, so the Actions log shows what happened ----
titles = re.findall(r"<title\b[^>]*>(.*?)</title>", html,
                    flags=re.IGNORECASE | re.DOTALL)
icons = re.findall(r"<link\b[^>]*\brel\s*=\s*[\"'][^\"']*icon[^\"']*[\"'][^>]*>",
                   html, flags=re.IGNORECASE)

print("characters before : %d" % len(before))
print("characters after  : %d" % len(html))
print("titles now        : %r" % titles)
print("icon links now    : %d" % len(icons))
for link in icons:
    print("  " + link.strip())

if titles != [TITLE]:
    sys.exit("fix_head.py: expected exactly one title, got %r" % titles)
if len(icons) != 3:
    sys.exit("fix_head.py: expected 3 icon links, got %d" % len(icons))

print("fix_head.py: head rewritten")
