# MARK — a self-learning agent without a neural network 🧠

> ⚠️ **Warning: this is a vibe-coded / slop project.**
> It was written in bursts, by feel, with an AI assistant in the loop. There is no
> formal spec, no test suite guaranteeing correctness, and no promise that the design
> is sane. It works the way it works. Treat it as an experiment, not as production code.

**Core:** Common Lisp (memory, rules, dialogue, tools)
**Generator:** Python (variable-order Markov chain over one shared corpus)
**Languages:** English, Russian, Chinese, Arabic — UI and rules; one memory, one corpus

## Run

```bash
./run.sh          # chat in the console
```

## Chat commands

Everything is a Lisp-style form: `(name args...)`. Plain text is just talk — Mark
learns from it on his own.

| Command | Meaning |
|---|---|
| `help` | list every tool |
| `(remember question => answer)` | teach a pair |
| `(recall question)` | look a pair up |
| `(absorb text)` | append a line to the shared corpus |
| `(improvise [word])` | generate a phrase with the Markov chain |
| `(forget question)` | drop a pair |
| `(dream)` | rebuild memory now (drop junk, merge similar) |
| `(stats)` | how many pairs are known |
| `(memory)` | dump the memory |
| `(temp 0.9)` | Markov temperature |
| `(creativity on\|off\|0.2)` | random creativity spikes |
| `(language en\|ru\|zh\|ar)` | switch the UI language |
| `(rules)` | rule registry: alive, weak, dead (`☠`) |
| `(evolve)` | hold the generation trial now |
| `(revive name)` | revive a dead rule |
| `(persona name)` / `(persona)` / `(persona -)` | enable / show / drop a persona |
| `(persona-define name traits...)` | create a persona |
| `(personas)` | list personas |
| `(persona-teach text)` | feed a phrase into the active persona |
| `(persona-speak [word])` | generate in the persona's style |
| `(goal "text")`, `(status)`, `(log)`, `(stop)` | agent goals and journal |
| `(goals)`, `(agent-clear)` | agent goals from disk / erase them |
| `(tree query)` | build a file tree through mark-fs |
| `(macro name (x) => text {x})`, `(macros)`, `(run name arg)`, `(macro-forget name)` | text macros |
| `(code name (x) "(format nil ... x)")`, `(codes)`, `(code-forget name)`, then `(name arg)` | Lisp functions Mark can run |
| `(exam-add q => a)`, `(exam)`, `(exam-from-memory)` | the exam over memory |
| `(fitness)`, `(generation N)`, `(layers)` | beam search over states |
| `(journal)`, `(state-tree)`, `(rollback N)`, `(save-state)` | the state journal |
| `exit` | quit |

Correcting a guess: `correct: answer` (or `правильно: answer`); rating: `+` / `-`.

## ELIZA 2.0 — Mark decides (`eliza2.lisp`)

The core answers one message at a time; `eliza2.lisp` wraps `process-message`
and turns answering into a **competition of candidates**, not a rule cascade.
ELIZA is one voice of six, never the priority layer. Loaded after the brain
(`brain.lisp`, `api-brain.lisp`).

For a message Mark builds candidates and each gets a score:

| source | when it speaks | score |
|---|---|---|
| `count` | insults / praise counters — the only canned lines left, and they are state, not a script | 75 |
| `followup` | short «а почему / и что» — memory looked up with the PREVIOUS question | 95 |
| `memory` | exact words found in memory | 100 + 3/wоrd |
| `memory-stem` | same after cutting Russian endings («желейку» finds «желейка») | 85 + 3/word |
| `eliza` | reflection rules; **penalised** when it says «говоришь обо мне», when it repeats the last 3 turns, or repeats itself | 50 − penalties |
| `markov-topic` | Markov seeded with the current topic, only in the language of the message | 60 (+15 if the topic word survives) |
| `markov` | Markov from scratch, same language rule | 30 |

There are deliberately **no scripted chat replies**: everything above that is not a
counter comes out of memory or the corpus. The best candidate over 20 wins; if nothing scores, a phrase is generated in the
language of the message. Markov generation is run with `*lang*` bound to that
language, because `MARKOV_LANG` (and therefore the whole chain) otherwise stays
on the UI default and answers English to Russian text.
An answer that just echoes the question (or replays the previous answer from a
candidate) is replaced by a memory/topic reply instead of being printed.

Other context kept from v1.2:
**`*ctx*`** last 8 turns, **topic** (length × recency, minus stop words,
insults, praise), **`*topic-stack*`** last 5 themes, **counters** for insults
and praise, tools `(ctx)` `(topic)` `(topics)`.

## Languages (v1.1)## Languages (v1.1)

The language is **data**, not code: `lang.lisp` holds one table per language
(`:en`, `:ru`, `:zh`, `:ar`) with `:stop-words`, `:eliza-rules`, `:mirror-pairs`,
`:tool-rules` and `:msgs`. `core.lisp` only calls `(say :key ...)`.

- default is **EN**; `(language ru|zh|ar)` switches, `(language)` shows the current one;
- **one memory** (`memory.lisp`) and **one corpus** (`corpus.txt`) are shared by all
  four languages — a Russian question can be answered from an English pair;
- Mark prefers the alphabet of the active language: `markov.py --lang xx` keeps the
  chain inside that script and picks a matching seed;
- rules of every language are seeded into the health registry at start, so switching
  does not kill the statistics.

CJK note: Chinese has no spaces, so `normalize` splits it per character
(`我 想 学 习`) and ZH rule keys are space-padded at load time.

## How it works (no neural net)

1. **Memory** (`memory.lisp`) — `(question answer call confidence)` quadruples.
   `recall` matches by word intersection; guesses are stored with confidence 0.4.
2. **Corpus** (`corpus.txt`) — one shared file for all four languages: every line Mark
   hears, plus whatever you feed him. On the first run it is seeded from
   `default_corpus.txt` (73 phrases x 4 languages) and then grows; it is runtime state, so
   git does not track it.
3. **Markov chain** (`markov.py`) — variable order (up to 5) with interpolation between
   context lengths, temperature and creativity spikes.
4. If Mark does not know an answer he says so and improvises a phrase. You teach him,
   he remembers. That is the whole idea.

## Rules live and die (v0.7), dreams (v0.8)

- every ELIZA rule and tool rule has health: fired this generation — grows; never
  fired — decays and dies (stops applying), but can be revived;
- every 25 messages Mark "sleeps" and rebuilds memory: drops junk, merges similar
  questions (word Jaccard ≥ 0.75), collapses exact duplicates.

## Personas (v0.9)

`(persona name)` makes Mark speak in a character's voice, with a separate memory file
(`memory_<name>.lisp`) and corpus (`corpus_<name>.txt`).

## Agent mode (v1.0)

Goals and the journal live on disk (`agent-state.lisp`): `(goal "...")`, `(status)`,
`(log)`, `(stop)`. `(tree query)` calls mark-fs (Lisp brain → Python hands) and
materializes a file structure in `out/`.

## convert.py — dialogue logs into datasets and memory

Turns logs into three formats: ShareGPT, LLaMA-ChatML and **Mark's memory**.

```bash
python3 convert.py                          # reads tg_logs.json
python3 convert.py result.json              # any input
python3 convert.py result.json --out dump   # output prefix
python3 convert.py result.json --names      # "Author: text" (group chats)
```

Input formats: a raw Telegram export (`result.json`; `text` may be a string or a list
of entities) or a list of sessions (`[{"messages": [{"role", "content"}]}]`). Pairs are
built on author change (non-overlapping); service messages and `/commands` are skipped.

Output: `<out>_sharegpt.json`, `<out>_llama.txt`, `<out>_lisp.lisp` — the last one is
`(("question" "answer" nil 1.0) ...)`, ready to be loaded as `memory.lisp` (this
OVERWRITES the current memory, so back it up first).

## Files

```
core.lisp      brain: memory, recall, ELIZA, rules, macros, agent, process-message
lang.lisp      language tables: EN / RU / ZH / AR (data only)
memory.lisp    persisted question → answer pairs
corpus.txt     runtime corpus: everything Mark has heard (not tracked by git)
default_corpus.txt
               the base corpus shipped with the repo (73 phrases x 4); the first run
               copies it to corpus.txt when corpus.txt is missing
markov.py      phrase generator (variable order, --lang filter)
brain.lisp     console chat loop
agent.sh       agent mode with planner/journal
explore.lisp   beam search over agent states (ISLM idea)
web/           browser panel (python stdlib + api-brain.lisp)
archive/       the old 4 MB Russian corpus, kept aside
```

## Roadmap

- [x] v0.1 memory + rules + Markov
- [x] v0.4 real agent: goals, planner, journal, functions on the fly, Lisp syntax
- [x] v0.5 feedback `+` / `-` (pin or demote the last answer)
- [x] v0.6 web panel instead of Telegram
- [x] v0.7 rule evolution: health, death, revival
- [x] v0.8 dreams: overnight memory consolidation
- [x] v0.9 personas: per-persona memory and generator
- [x] v1.0 autonomy (on-disk goals/journal), creativity spikes, mark-fs integration
- [x] v1.1 language layer: EN / RU / ZH / AR, one memory, one corpus, base corpus only
- [x] v1.2 ELIZA 2.0: ranked rules, wildcard captures, topic stack
- [x] v1.3 candidates + scores: Mark picks the source, ELIZA is not the boss
- [ ] v1.4 log which source won each time, feed it back into the scores
