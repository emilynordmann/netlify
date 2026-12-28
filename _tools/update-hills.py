"""Bring newer hill data into the hills app.

The article links are added to the original "Munro of the day" page on claude.ai.
This copies the hill data out of a saved copy of that page into hills/hills-data.js.
It changes nothing else, so the app's own code and wording are left alone.

Fixes from the review of 27 December 2026 are kept in hills-corrections.json and put
back on every import: dead links and their replacements, two accents, and Wikipedia
articles for the Corbetts, Fionas and Donalds. Add any later fix there, not to the data.

    python _tools/update-hills.py path/to/saved-page.html

It stops without writing anything if the new data looks wrong: a list or a hill has
gone missing, a grid reference or link is malformed, or a hill has lost its articles.
Add --force to accept hills or articles that were removed on purpose.
"""
import json
import re
import sys
from pathlib import Path

OUT = Path(__file__).resolve().parent.parent / "hills" / "hills-data.js"
FIXES = Path(__file__).resolve().parent / "hills-corrections.json"
LISTS = ["munros", "corbetts", "fionas", "donalds"]
DECODER = json.JSONDecoder()


def read_object(s, i):
    """Read a JavaScript object literal at s[i]: bare keys and ...{} spreads allowed.
    Below the bare keys the values are ordinary JSON. Returns (dict, end)."""
    assert s[i] == "{", f"expected an object at {i}"
    i += 1
    out = {}
    while True:
        while s[i] in ", \t\r\n":
            i += 1
        if s[i] == "}":
            return out, i + 1
        if s.startswith("...", i):
            more, i = read_object(s, i + 3)
            out.update(more)
            continue
        m = re.compile(r'"([^"]+)"\s*:\s*|([A-Za-z_]\w*)\s*:\s*').match(s, i)
        if not m:
            raise ValueError(f"cannot read the data near: {s[i:i + 60]!r}")
        key, i = m[1] or m[2], m.end()
        out[key], i = read_object(s, i) if s[i] == "{" else DECODER.raw_decode(s, i)


def load(path):
    text = Path(path).read_text(encoding="utf-8")
    start = text.find("const DATA=")
    if start < 0:
        sys.exit(f"No hill data found in {path}")
    return read_object(text, start + len("const DATA="))[0]


def correct(data):
    fix = json.loads(FIXES.read_text(encoding="utf-8"))
    for k in LISTS:
        arts = data[k].get("A", {})
        for slug, links in arts.items():
            arts[slug] = [fix["links"].get(a[2], a) for a in links]
        for m in data[k]["M"]:
            m[1] = fix["names"].get(k, {}).get(m[0], m[1])
            m[5] = m[5] or fix["wikipedia"].get(k, {}).get(m[0], "")
    for k, slugs, old, new in fix["links_for"]:
        arts = data[k]["A"]
        for slug in slugs:
            arts[slug] = [new if a[2] == old else a for a in arts[slug]]


def problems(data):
    for k in LISTS:
        if k not in data:
            yield f"the {k} list is missing"
            continue
        hills = data[k]["M"]
        slugs = [m[0] for m in hills]
        if len(set(slugs)) != len(slugs):
            yield f"{k}: a hill appears twice"
        for m in hills:
            if not re.fullmatch(r"[a-z0-9-]+", m[0]):
                yield f"{k}: odd page address {m[0]!r}"
            if not re.fullmatch(r"N[A-Z]\d{6}", m[4]):
                yield f"{k}: odd grid reference for {m[1]}: {m[4]}"
            if any("<" in str(x) for x in m):
                yield f"{k}: unexpected markup in {m[1]}"
        for t in data[k].get("T", []):
            if "<" in t[0] or not re.fullmatch(r"N[A-Z]\d{6}", t[2]) or not 0 <= t[3] < len(hills):
                yield f"{k}: problem with the Top {t[0]}"
        for slug, arts in data[k].get("A", {}).items():
            if len({a[2] for a in arts}) != len(arts):
                yield f"{k}: the same article twice for {slug}"
            for a in arts:
                if len(a) != 3 or not re.fullmatch(r'https?://[^\s"<>]+', a[2]):
                    yield f"{k}: bad article link for {slug}: {a}"


def losses(old, new):
    for k in LISTS:
        gone = {m[0] for m in old[k]["M"]} - {m[0] for m in new[k]["M"]}
        if gone:
            yield f"{k}: hills gone: {', '.join(sorted(gone))}"
        lost = set(old[k].get("A", {})) - set(new[k].get("A", {}))
        if lost:
            yield f"{k}: hills with no articles any more: {', '.join(sorted(lost))}"


def main():
    args = [a for a in sys.argv[1:] if a != "--force"]
    if len(args) != 1:
        sys.exit(__doc__)
    new = load(args[0])
    if all(k in new for k in LISTS):
        correct(new)
    bad = list(problems(new))
    if bad:
        sys.exit("Nothing written.\n" + "\n".join(bad))
    old = load(OUT) if OUT.exists() else None
    if old and "--force" not in sys.argv:
        bad = list(losses(old, new))
        if bad:
            sys.exit("Nothing written. Use --force if this is intended.\n" + "\n".join(bad))
    body = json.dumps({k: new[k] for k in LISTS}, ensure_ascii=False, separators=(",", ":"))
    OUT.write_text(
        "// Hill data for the app. Made by _tools/update-hills.py: do not edit by hand.\n"
        f"const DATA={body};\n", encoding="utf-8", newline="\n")
    for k in LISTS:
        hills, arts = new[k]["M"], new[k].get("A", {})
        have = sum(m[0] in arts for m in hills)
        before = f" (was {len(old[k].get('A', {}))})" if old else ""
        print(f"{k}: {len(hills)} hills, {have} with articles{before}")
        stray = set(arts) - {m[0] for m in hills}
        if stray:
            print(f"  note: articles that match no hill: {', '.join(sorted(stray))}")


if __name__ == "__main__":
    main()
