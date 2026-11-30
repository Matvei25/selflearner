#!/usr/bin/env python3
"""Cross-language bridge for MARK's memory.

default_corpus.txt is a PARALLEL corpus: every 4 lines are the same phrase in
en / ru / zh / ar. That gives a free word-level bridge: two words that occur in
the same phrase-group are each other's translations.

  python3 lexicon.py build                 -> writes lexicon.json
  python3 lexicon.py expand "what is your name" ru
  python3 lexicon.py pairs слово

Kept deliberately simple: co-occurrence over phrase groups, score = 1/df so a
word shared by many groups ("is") does not outvote a specific one ("name").
"""
import json
import os
import re
import sys

HERE = os.path.dirname(os.path.abspath(__file__))
CORPUS = os.path.join(HERE, "default_corpus.txt")
LEX = os.path.join(HERE, "lexicon.json")

LANGS = ["en", "ru", "zh", "ar"]
CYR = re.compile(r"[\u0400-\u04FF]")
CJK = re.compile(r"[\u4e00-\u9fff]")
ARB = re.compile(r"[\u0600-\u06FF]")


def script_of(tok):
    if CYR.search(tok):
        return "ru"
    if CJK.search(tok):
        return "zh"
    if ARB.search(tok):
        return "ar"
    if re.search(r"[A-Za-z]", tok):
        return "en"
    return None


def norm(tok):
    tok = tok.strip().lower()
    return tok


def tokenize(line):
    """word tokens; CJK is padded per ideograph, like MARK's normalize does"""
    out = []
    for chunk in line.split():
        out.append(norm(chunk))
        # split a CJK chunk into single characters, keep them together as a token too
    chars = []
    for ch in line:
        if CJK.match(ch):
            chars.append(ch)
    return [t for t in out if t] + chars


def build():
    if not os.path.exists(CORPUS):
        print("no corpus:", CORPUS, file=sys.stderr)
        return 1
    lines = [l.rstrip("\n") for l in open(CORPUS, encoding="utf-8") if l.strip()]
    groups = [lines[i:i + 4] for i in range(0, len(lines) - 3, 4)]
    groups = [g for g in groups if len(g) == 4]

    df = {}          # word -> number of groups it appears in
    link = {}        # (word, other_word) -> number of shared groups
    for g in groups:
        words = set()
        for line in g:
            words.update(tokenize(line))
        for w in words:
            df[w] = df.get(w, 0) + 1
        per = [set(tokenize(l)) for l in g]
        for i, src in enumerate(per):
            for j, dst in enumerate(per):
                if i == j:
                    continue
                for a in src:
                    for b in dst:
                        link[(a, b)] = link.get((a, b), 0) + 1

    trans = {}
    for (a, b), c in link.items():
        score = c / df.get(b, 1)
        key = a
        cur = trans.setdefault(key, [])
        cur.append([b, round(score, 4)])
    for k in trans:
        # ties: the more specific word (smaller df) goes first
        trans[k].sort(key=lambda p: (-p[1], df.get(p[0], 99)))
        trans[k] = trans[k][:12]
    json.dump({"groups": len(groups), "df": df, "trans": trans},
              open(LEX, "w", encoding="utf-8"), ensure_ascii=False)
    print("групп: %d, слов: %d, связей: %d -> %s" % (len(groups), len(df), len(trans), LEX))
    return 0


def load():
    if not os.path.exists(LEX):
        build()
    return json.load(open(LEX, encoding="utf-8"))


def expand_all(text, **kw):
    """translate into every language except the one the query is written in"""
    toks = [w for w in tokenize(text) if w]
    src = script_of(toks[0]) if toks else None
    out, seen = [], set()
    for lg in LANGS:
        if lg == src:
            continue
        for w in expand(text, lg, **kw):
            if w not in seen:
                seen.add(w)
                out.append(w)
    return out


def expand(text, target, topk=9, min_score=0.5, max_df=8):
    """Translate the words of a query into TARGET using the parallel corpus.

    Word-by-word translation is ambiguous ("how" -> как / сколько), so the
    candidates of all query words are INTERSECTED first: only the readings that
    co-occur in the whole sentence survive. Expansion is refused outright when
    some word is unknown (coverage < 1) — otherwise a half-understood query
    would drag the wrong memory pair up."""
    d = load()
    trans, df = d["trans"], d["df"]
    toks = [w for w in tokenize(text) if w and script_of(w) != target]
    if not toks:
        return []
    sets = []
    for w in toks:
        cands = [p[0] for p in trans.get(w, [])
                 if p[1] >= min_score and script_of(p[0]) == target and df.get(p[0], 1) <= max_df]
        if not cands:
            return []          # unknown word — no coverage, do not guess
        sets.append(set(cands[:topk]))
    if len(sets) >= 2:
        inter = set.intersection(*sets)
        if inter:
            return sorted(inter)
    res, seen = [], set()
    for cands in sets:                     # no agreement: take the strongest one per word
        for c in sorted(cands)[:1]:
            if c not in seen:
                seen.add(c)
                res.append(c)
    return res


def main():
    argv = sys.argv[1:]
    cmd = argv[0] if argv else "build"
    if cmd == "build":
        return build()
    if cmd == "expand":
        text = argv[1] if len(argv) > 1 else ""
        target = argv[2] if len(argv) > 2 else "ru"
        words = expand_all(text) if target in ("all", "*") else expand(text, target)
        print(" ".join(words))
        return 0
    if cmd == "pairs":
        d = load()
        w = argv[1] if len(argv) > 1 else ""
        for b, s in d["trans"].get(w.lower(), []):
            print("%-20s %.3f" % (b, s))
        return 0
    print("usage: lexicon.py build | expand TEXT LANG | pairs WORD", file=sys.stderr)
    return 2


if __name__ == "__main__":
    sys.exit(main())
