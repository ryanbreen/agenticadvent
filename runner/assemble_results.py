#!/usr/bin/env python3
"""Builds <year>/dayNN/results.json (the file Vigil's Advent of Code page reads) from the per-day pieces, atomically.

Inputs, all optional (a missing piece means "not there yet"):
  <year>/dayNN/problem.md        first line "# Day N: Title"
  <year>/dayNN/answers.json      {"part1": "...", "part2": "..."}   answers adventofcode.com accepted
  <year>/dayNN/<lang>/result.json
      {"status": "solved|wrong|failed|building", "part1": "...", "part2": "...",
       "runtimeMs": 7.3, "memoryMB": 1.9, "loc": 48, "source": "2026/day01/rust/src/main.rs"}
  <year>/dayNN/idiomatic.json    {"<lang>": {"score": 8.5, "notes": "..."}, "judge": "gpt-6.2-sol"}
Also rewrites <year>/calendar.json from the day folders present.

usage: assemble_results.py <year> [day ...]   (no days = every day folder)
"""
import datetime as dt
import json
import os
import pathlib
import re
import sys
import tempfile

ROOT = pathlib.Path(__file__).resolve().parent.parent
LANGS = [
    ("arm64", "ARM64 Assembly"), ("c", "C"), ("cpp", "C++"), ("rust", "Rust"), ("zig", "Zig"), ("go", "Go"),
    ("java", "Java"), ("node", "Node.js"), ("python", "Python"), ("ruby", "Ruby"), ("php", "PHP"), ("perl", "Perl"),
    ("bash", "Bash"), ("clojure", "Clojure"), ("lisp", "Common Lisp"), ("coldfusion", "ColdFusion"),
]
TOTAL_DAYS = {2025: 12, 2026: 12}


def now():
    return dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def read_json(path):
    try:
        return json.loads(path.read_text(encoding="utf-8"))
    except (OSError, ValueError):
        return None


def write_atomic(path, data):
    path.parent.mkdir(parents=True, exist_ok=True)
    fd, tmp = tempfile.mkstemp(dir=path.parent, prefix=".tmp-", suffix=".json")
    with os.fdopen(fd, "w", encoding="utf-8") as out:
        json.dump(data, out, indent=2, ensure_ascii=False)
        out.write("\n")
    os.replace(tmp, path)


def assemble(year, day):
    folder = ROOT / str(year) / f"day{day:02d}"
    title = None
    try:
        first = (folder / "problem.md").read_text(encoding="utf-8").splitlines()[0]
        match = re.match(r"#\s*Day\s+\d+:\s*(.+)", first)
        title = match.group(1).strip() if match else None
    except (OSError, IndexError):
        pass
    answers = read_json(folder / "answers.json") or {}
    judged = read_json(folder / "idiomatic.json") or {}
    known = dict(LANGS)
    extra = sorted(p.name for p in folder.iterdir() if p.is_dir() and p.name not in known and (p / "result.json").exists())
    languages = []
    for lang_id in [l for l, _ in LANGS] + extra:
        result = read_json(folder / lang_id / "result.json")
        idiom = judged.get(lang_id) if isinstance(judged.get(lang_id), dict) else None
        if result is None and idiom is None:
            languages.append({"id": lang_id, "name": known.get(lang_id, lang_id), "status": "pending"})
            continue
        result = result or {}
        correct = {}
        for part in ("part1", "part2"):
            got, want = result.get(part), answers.get(part)
            correct[part] = None if got is None or want is None else str(got).strip() == str(want).strip()
        status = result.get("status", "building")
        if status == "solved" and False in correct.values():
            status = "wrong"
        languages.append({
            "id": lang_id, "name": known.get(lang_id, lang_id), "status": status,
            "part1": result.get("part1"), "part2": result.get("part2"), "correct": correct,
            "runtimeMs": result.get("runtimeMs"), "memoryMB": result.get("memoryMB"), "loc": result.get("loc"),
            "idiomatic": ({"score": idiom.get("score"), "judge": judged.get("judge"), "notes": idiom.get("notes")}
                          if idiom else None),
            "source": result.get("source"),
        })
    stars = sum(1 for part in ("part1", "part2") if answers.get(part) is not None)
    write_atomic(folder / "results.json", {
        "year": year, "day": day, "title": title, "stars": stars,
        "answers": {"part1": answers.get("part1"), "part2": answers.get("part2")},
        "languages": languages, "updatedAt": now(),
    })


def calendar(year):
    days = sorted(int(p.name[3:]) for p in (ROOT / str(year)).glob("day[0-9][0-9]") if (p / "problem.md").exists())
    write_atomic(ROOT / str(year) / "calendar.json",
                 {"year": year, "totalDays": TOTAL_DAYS.get(year, 25), "released": days, "updatedAt": now()})
    return days


def main():
    year = int(sys.argv[1])
    days = [int(d) for d in sys.argv[2:]] or calendar(year)
    calendar(year)
    for day in days:
        assemble(year, day)
        print(f"assembled {year} day {day}")


if __name__ == "__main__":
    main()
