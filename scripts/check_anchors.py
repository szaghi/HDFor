#!/usr/bin/env python3
"""Check that every link to a part of a page of the documentation leads to a heading of that page.

Usage: python3 scripts/check_anchors.py

VitePress fails its build on a link to a page that does not exist, not on a link to a part (`#...`) that does not: this
script reads every Markdown file of docs/ (the API pages and the built site left out) and README.md, finds the links to a
page of the site with a part, `[text](./writing#text)`, `[text](/guide/writing#text)`, `[text](#text)` or
`https://szaghi.github.io/HDFor/guide/writing#text`, and looks for that part among the headings of the page, made into
anchors as VitePress makes them (lower case, punctuation and spaces to `-`, a number for the second of two alike) or given
by `{#name}`. Exit status 1 if one is not found.
"""

from __future__ import annotations

import re
import sys
import unicodedata
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
DOCS = ROOT / "docs"
SITE = "https://szaghi.github.io/HDFor/"
SKIP = ("node_modules", ".vitepress", "api", "brand")
LINK = re.compile(r"\]\(([^)\s]+)\)")
HEADING = re.compile(r"^(#{1,6})\s+(.*?)\s*$")
EXPLICIT = re.compile(r"\s*\{#([^}]+)\}\s*$")
SPECIAL = re.compile(r"[\s~`!@#$%^&*()\-_+=\[\]{}|\\;:\"'\u201c\u201d\u2018\u2019<>,.?/]+")


def slug(text: str) -> str:
    """Return the anchor VitePress gives a heading (the slugify of @mdit-vue/shared)."""
    text = re.sub(r"`([^`]*)`", r"\1", text)  # code spans keep their text
    text = re.sub(r"\[([^\]]*)\]\([^)]*\)", r"\1", text)  # links keep their text
    text = unicodedata.normalize("NFKD", text)
    text = "".join(c for c in text if not unicodedata.combining(c))
    text = SPECIAL.sub("-", text).strip("-")
    text = re.sub(r"-{2,}", "-", text)
    if text[:1].isdigit():
        text = "_" + text
    return text.lower()


def anchors(page: Path) -> set[str]:
    """Return the anchors of the headings of a page."""
    found: set[str] = set()
    seen: dict[str, int] = {}
    fenced = False
    for line in page.read_text(encoding="utf-8").splitlines():
        if line.startswith("```"):
            fenced = not fenced
            continue
        match = HEADING.match(line)
        if fenced or not match:
            continue
        text = match.group(2)
        explicit = EXPLICIT.search(text)
        if explicit:
            found.add(explicit.group(1))
            continue
        name = slug(text)
        if name in seen:
            seen[name] += 1
            name = f"{name}-{seen[name]}"
        else:
            seen[name] = 0
        found.add(name)
    return found


def target(source: Path, link: str) -> tuple[Path, str] | None:
    """Return the page and the anchor a link leads to, or None if it is not a link to a part of a page of the site."""
    if link.startswith(SITE):
        link = "/" + link[len(SITE) :]
    elif "://" in link or link.startswith("mailto:"):
        return None
    if "#" not in link:
        return None
    path, anchor = link.split("#", 1)
    if not anchor:
        return None
    if not path:
        page = source
    else:
        base = DOCS if path.startswith("/") else source.parent
        page = (base / path.lstrip("/")).resolve()
        if page.suffix == ".html":
            page = page.with_suffix("")
        if page.is_dir() or path.endswith("/"):
            page = page / "index"
        if page.suffix != ".md":
            page = page.with_name(page.name + ".md")
    return page, anchor


def main() -> int:
    """Check every link to a part of a page."""
    pages = [p for p in DOCS.rglob("*.md") if not any(part in SKIP for part in p.relative_to(DOCS).parts)]
    pages.append(ROOT / "README.md")
    cache: dict[Path, set[str]] = {}
    checked, missing = 0, []
    for source in pages:
        fenced = False
        for number, line in enumerate(source.read_text(encoding="utf-8").splitlines(), 1):
            if line.startswith("```"):
                fenced = not fenced
            if fenced:
                continue
            for link in LINK.findall(line):
                found = target(source if source.parent != ROOT else DOCS / "index.md", link)
                if found is None:
                    continue
                page, anchor = found
                checked += 1
                if not page.exists():
                    missing.append(f"{source.relative_to(ROOT)}:{number}: {link}: no page {page.relative_to(ROOT)}")
                    continue
                if page not in cache:
                    cache[page] = anchors(page)
                if anchor not in cache[page]:
                    missing.append(f"{source.relative_to(ROOT)}:{number}: {link}: no heading #{anchor}")
    for line in missing:
        print(line)
    print(f"check_anchors: {checked} links to a part of a page, {len(missing)} not found")
    return 1 if missing else 0


if __name__ == "__main__":
    sys.exit(main())
