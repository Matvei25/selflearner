#!/usr/bin/env python3
"""MARK: contextual chain (variable order, interpolation, escape)
No neural network. Context depth up to MAX_ORDER words; when a long context
is missing from the corpus (or when variety is wanted) — smooth fallback to a shorter one.

Subcommands (compatible with the old markov.py):
  generate [seed [temp]] [--len N]      -- shared corpus corpus.txt
  learn text                            -- append to the shared corpus
  learn-file path                       -- merge a file into the shared corpus
  stats                                  -- lines in the corpus + index size
  persona-generate <name> [seed [temp]] [--len N]
  persona-learn <name> text
  persona-stats <name>
New:
  dump [seed] [--len N] -- phrase + which context fired (debug)
"""
import random, re, sys, os, pickle, collections, shutil

HERE = os.path.dirname(os.path.abspath(__file__))
CORPUS = os.path.join(HERE, "corpus.txt")
DEFAULT_CORPUS = os.path.join(HERE, "default_corpus.txt")  # seed shipped in git
LANG = os.environ.get("MARKOV_LANG")  # en | ru | zh | ar (empty = no filter)


def ensure_corpus(corpus=CORPUS, default=DEFAULT_CORPUS):
    """corpus.txt is runtime state (grown by absorb), so it is not tracked.
    The first run seeds it from default_corpus.txt instead of starting empty."""
    if not os.path.exists(corpus) and os.path.exists(default):
        shutil.copyfile(default, corpus)
        return True
    return False

MAX_ORDER = 5      # maximum context depth (words)
P_ESCAPE = 0.30    # probability of "escaping" to a shorter level (anti-quote)
EOL = "<eol>"      # end-of-line marker in the corpus
P_CONTINUE = 0.55  # probability of continuing with a new phrase after end of line
MIN_LINE_WORDS = 3  # corpus lines shorter than this are not indexed (noise)
P_STOP = 0.12  # probability of closing the phrase after reaching minimum length


def persona_corpus(name):
    """persona corpus file — the name is stripped of special characters."""
    safe = re.sub(r"[^а-яёa-z0-9_-]", "-", name.strip().lower()) or "никто"
    return os.path.join(HERE, f"corpus_{safe}.txt")


CJK_RANGES = ((0x3400, 0x4DBF), (0x4E00, 0x9FFF), (0xF900, 0xFAFF))

def is_cjk(ch):
    k = ord(ch)
    return any(lo <= k <= hi for lo, hi in CJK_RANGES)

def script_of(w):
    """which language a word belongs to — by the letters' alphabet"""
    for ch in w:
        if is_cjk(ch):
            return "zh"
        k = ord(ch)
        if 0x0400 <= k <= 0x04FF:
            return "ru"
        if 0x0600 <= k <= 0x06FF:
            return "ar"
        if ch.isalpha():
            return "en"
    return "en"

def tokens(text, eol=False):
    # Chinese has no spaces — split CJK per character, everything else by words
    t = []
    for chunk in re.findall(r"[а-яёa-z0-9\u0600-\u06ff]+|[\u3400-\u4dbf\u4e00-\u9fff\uf900-\ufaff]", text.lower()):
        if len(chunk) == 1 and is_cjk(chunk):
            t.append(chunk)
        else:
            t.extend(re.findall(r"[а-яёa-z0-9\u0600-\u06ff]+", chunk))
    if eol:
        t.append(EOL)
    return t


# ---------- building the context index ----------
def build(corpus=CORPUS):
    """idx: {'word1 word2 .. wordN': Counter(next)} for N=1..MAX_ORDER.
    Lines shorter than MIN_LINE_WORDS are dropped: in a dialogue corpus they are noise
    ("hi", "ok") that makes the chain break on the very first word."""
    idx = {}
    try:
        f = open(corpus, encoding="utf-8", errors="replace")
    except FileNotFoundError:
        return idx
    with f:
        for line in f:
            t = tokens(line, eol=True)
            if len(t) - 1 < MIN_LINE_WORDS:
                continue
            for i in range(1, len(t)):
                upto = min(MAX_ORDER, i)
                for n in range(1, upto + 1):
                    ctx = " ".join(t[i - n:i])
                    d = idx.get(ctx)
                    if d is None:
                        d = idx[ctx] = collections.Counter()
                    d[t[i]] += 1
    # starting words per language: a random seed of the right alphabet, so the chain
    # does not start a phrase in Russian while in EN mode
    seeds = {}
    for k in idx:
        if " " in k:
            continue
        lang = script_of(k)
        seeds.setdefault(lang, []).append(k)
    idx["__seeds__"] = seeds
    return idx


def cache_path(corpus):
    return corpus + f".ctx{MAX_ORDER}c.pkl"


def load_index(corpus=CORPUS):
    """index with an on-disk cache: rebuild only if the corpus is newer than the cache"""
    cp = cache_path(corpus)
    try:
        if os.path.getmtime(cp) >= os.path.getmtime(corpus):
            with open(cp, "rb") as f:
                return pickle.load(f)
    except (FileNotFoundError, EOFError, pickle.UnpicklingError):
        pass
    idx = build(corpus)
    try:
        with open(cp, "wb") as f:
            pickle.dump(idx, f, protocol=4)
    except OSError:
        pass
    return idx


# ---------- word selection ----------
def weighted_pick(weights, temp, top_p=1.0):
    """weights: {word: weight}. temp>1 — more variety, <1 — more predictable.
    top_p — the "nucleus": 0.5 means take only half of the probability mass of the
    most likely continuations (polite speech), 1.0 — the whole tail, including rare words (rough)."""
    items = sorted(weights.items(), key=lambda kv: -kv[1])
    if top_p < 1.0:
        total_all = sum(w for _, w in items)
        if total_all > 0:
            acc0, keep = 0.0, []
            for w, weight in items:
                keep.append((w, weight))
                acc0 += weight
                if acc0 / total_all >= top_p:
                    break
            items = keep
    ws = [max(w, 1e-9) ** (1.0 / max(temp, 0.05)) for _, w in items]
    total = sum(ws)
    if total <= 0:
        return items[-1][0]
    r = random.random() * total
    acc = 0.0
    for (w, _), weight in zip(items, ws):
        acc += weight
        if r <= acc:
            return w
    return items[-1][0]


STYLES = {
    # polite: only typical, half the mass, frequent continuations, less escape
    "polite": dict(temp=0.7, top_p=0.5, min_count=3, escape=0.20),
    # raw: the whole tail, including rare and one-off words, more escape
    "raw":    dict(temp=1.6, top_p=1.0, min_count=1, escape=0.40),
    # middle ground
    "normal": dict(temp=1.05, top_p=0.85, min_count=1, escape=0.30),
}


def next_word(idx, out, temp=1.0, ban=(), top_p=1.0, min_count=1, escape=None, lang=None):
    """interpolation of levels: long context weighs more, short adds
    variety. Unreliable levels (depth >=3 with sparse statistics) are
    skipped — otherwise the chain quotes the corpus verbatim.
    ban — words that must not be chosen (e.g. EOL in the middle of a phrase).
    Returns (word, fired_context)."""
    maxn = min(MAX_ORDER, len(out))
    levels = []                       # [(n, ctx, total)] from long to short
    for n in range(maxn, 0, -1):
        ctx = " ".join(out[-n:])
        c = idx.get(ctx)
        if not c:
            continue
        total = sum(c.values())
        # sparse deep context is almost certainly a quote; sometimes drop it
        if n >= 3 and total <= 2 and random.random() < 0.75:
            continue
        levels.append((n, ctx, total))
    if not levels:
        return None, None

    start = 0
    esc = P_ESCAPE if escape is None else escape
    if len(levels) > 1 and random.random() < esc:
        start = random.randint(1, len(levels) - 1)

    mix = {}
    ban = set(ban)
    for n, ctx, total in levels[start:]:
        k = (n / MAX_ORDER) ** 1.5    # level contribution: deeper — stronger
        for w, cnt in idx[ctx].items():
            if w in ban or cnt < min_count:
                continue
            if lang and w != EOL and script_of(w) != lang:
                continue   # the chain must not drift into another alphabet
            weight = (cnt / total) * k
            if w in out[-5:]:          # anti-repeat: the word was just used
                weight *= 0.15
            mix[w] = mix.get(w, 0.0) + weight
    if not mix:
        return None, None
    return weighted_pick(mix, temp, top_p), levels[start][1]


def generate(seed="ага", limit=15, temp=None, corpus=CORPUS, explain=False,
             style="normal", lang=None):
    """Generates text as a sequence of phrases. style: polite | normal | raw.
    polite — "the average of everything" (typical, frequent continuations, narrow nucleus),
    raw — "varied options" (the whole tail, including rare and rough words)."""
    cfg = dict(STYLES.get(style, STYLES["normal"]))
    t = cfg["temp"] if temp is None else temp
    idx = load_index(corpus)
    if not idx:
        return "..."
    lang = lang if lang is not None else LANG
    seeds_by_lang = idx.get("__seeds__", {}) if isinstance(idx, dict) else {}

    def pick_seed():
        pool = seeds_by_lang.get(lang) if lang else None
        if not pool:
            pool = [k for k in seeds_by_lang.values() for k in k] if seeds_by_lang else []
        return random.choice(pool) if pool else None

    base = tokens(seed)
    if lang and base and script_of(base[0]) != lang:
        base = []                    # seed is in the wrong alphabet — take one of our own

    def rand_seed():
        s0 = pick_seed()
        if s0:
            return [s0] if isinstance(s0, str) else list(s0)
        keys = [k for k in idx if not k.startswith("__")]
        return list(random.choice(keys).split()) if keys else []

    if not base:
        base = rand_seed()

    phrases_raw = []              # completed phrases
    MIN_PHRASE = 3                # do not end a phrase shorter than three words
    steps = 0
    # A seed whose chain has no continuation used to be echoed back verbatim.
    # Now a dead end restarts from a random seed instead (up to 4 tries).
    # A given seed is honoured: a dead end returns it unchanged (the caller decides).
    # Only a seedless call may pick a fresh random start.
    tries = 4 if not (seed or "").strip() else 1
    for attempt in range(tries):
        start = base if attempt == 0 else rand_seed()
        if not start:
            break
        seg = list(start)             # current phrase
        steps = 0
        while steps < limit:
            # EOL is always banned: we set the length ourselves, otherwise the phrase breaks on the first word
            w, ctx = next_word(idx, seg, t, ban=(EOL,), top_p=cfg["top_p"],
                               min_count=cfg["min_count"], escape=cfg["escape"], lang=lang)
            if w is None:
                break
            steps += 1
            seg.append(w)
            # we decide ourselves when the phrase is over
            if len(seg) >= MIN_PHRASE and random.random() < P_STOP:
                phrases_raw.append(seg)
                if random.random() < P_CONTINUE and steps < limit:
                    s1 = pick_seed()
                    seg = [s1] if s1 else seg[-1:]
                    steps += len(seg)
                else:
                    break
        if steps > 0:
            if seg:
                phrases_raw.append(seg)
            break

    phrases = []
    for s in phrases_raw:
        s = [w for w in s if w != EOL]
        if not s:
            continue
        line = " ".join(s)
        if line in phrases:          # do not repeat the same segment verbatim
            break
        phrases.append(line)
    text = ". ".join(phrases)
    if explain and used:
        return f'{text}\n[context fired: "{used}"]'
    return text


def learn(text, corpus=CORPUS):
    with open(corpus, "a", encoding="utf-8") as f:
        f.write(text.strip() + "\n")


def learn_file(path, corpus=CORPUS):
    with open(path, encoding="utf-8") as f:
        content = f.read()
    if content:
        with open(corpus, "a", encoding="utf-8") as out:
            out.write(content if content.endswith("\n") else content + "\n")


def stats(corpus=CORPUS):
    try:
        n = sum(1 for _ in open(corpus, encoding="utf-8", errors="replace"))
    except FileNotFoundError:
        n = 0
    idx = load_index(corpus)
    deep = sum(1 for k in idx if not k.startswith("__") and k.count(" ") + 1 == MAX_ORDER)
    print(f"corpus lines: {n}; contexts: {len(idx)}; depth {MAX_ORDER}: {deep}")


if __name__ == "__main__":
    ensure_corpus()
    argv = list(sys.argv[1:])
    limit = 15
    style = "normal"
    if "--len" in argv:
        i = argv.index("--len")
        limit = int(argv[i + 1])
        del argv[i:i + 2]
    if "--style" in argv:
        i = argv.index("--style")
        style = argv[i + 1]
        del argv[i:i + 2]
    lang = LANG
    if "--lang" in argv:
        i = argv.index("--lang")
        lang = argv[i + 1]
        del argv[i:i + 2]
    cmd = argv[0] if argv else "generate"
    if cmd == "generate":
        seed = argv[1] if len(argv) > 1 else "ага"
        temp = float(argv[2]) if len(argv) > 2 else None
        print(generate(seed, limit, temp, style=style, lang=lang))
    elif cmd == "dump":
        seed = argv[1] if len(argv) > 1 else "ага"
        print(generate(seed, limit, None, explain=True, style=style, lang=lang))
    elif cmd == "learn":
        learn(" ".join(argv[1:]))
    elif cmd == "learn-file":
        learn_file(argv[1])
    elif cmd == "stats":
        stats()
    elif cmd == "persona-generate":
        name = argv[1]
        seed = argv[2] if len(argv) > 2 else "ага"
        temp = float(argv[3]) if len(argv) > 3 else None
        print(generate(seed, limit, temp, persona_corpus(name), style=style))
    elif cmd == "persona-learn":
        name = argv[1]
        learn(" ".join(argv[2:]), persona_corpus(name))
    elif cmd == "persona-stats":
        stats(persona_corpus(argv[2]))
    else:
        print(__doc__)
