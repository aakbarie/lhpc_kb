# Document expansion: questions per passage

This experiment checks whether search finds letters better when each passage is indexed together with a few questions a reader might ask about it, written once at build time. Search itself stays the same, and nothing extra runs when someone searches.

| Script | What it does |
|---|---|
| `generate.R` | Writes 3 questions per passage with a local Ollama model (default `apl-qwen3.5`) into `data/experiments/expansion.jsonl`. It works through passages in a fixed seeded order, and if stopped it picks up where it left off. |
| `pilot.R` | Picks the pilot set: the first 3,000 passages in that same order. It leaves out the 377 passages on the pages the harder set's questions were written from. It writes them as shards for another writer, using the same instructions. |
| `score.R` | Indexes the questions next to the passages and scores both eval sets. `--words` scores search by words alone. `--source FILE` picks the writer. `--only data/experiments/pilot_chunks.csv` scores only the pilot passages, so two writers can be compared on the same set. |

The harder set's questions came from Claude subagents writing about the 104 sampled passages. A Claude writer handed those same passages could reproduce those questions, so the pilot leaves those pages out. Expansions on other pages of the same letter still count. That makes these numbers a lower bound.

## Pilot, 2026-12-14: Fable on 3,000 passages (25%)

Fable subagents wrote 9,000 questions, about 15 words each. Every passage got exactly three. This took 24 subagents of 125 passages each, about 3.9M tokens in all, and about 3 minutes.

| Harder set (102 questions) | first | top 3 | top 8 | MRR | lay first |
|---|---|---|---|---|---|
| words only, today | 0.44 | 0.60 | 0.72 | 0.54 | 0.20 |
| words + questions | 0.46 | 0.67 | 0.78 | 0.58 | 0.33 |
| words + questions, translated | 0.48 | 0.69 | 0.78 | 0.59 | 0.33 |
| shipped (two embedding models + words) | 0.63 | 0.80 | 0.88 | 0.73 | 0.57 |
| shipped, words with questions | 0.61 | 0.82 | 0.91 | 0.73 | 0.53 |
| shipped, questions as a lane | 0.62 | 0.82 | 0.90 | 0.73 | 0.60 |
| shipped, words with questions, translated | 0.63 | 0.82 | 0.92 | 0.74 | 0.53 |

The standard set (43 questions) went from 0.84 to 0.88 first place with words only. With the shipped search it stayed at 0.95 / 0.96 / 0.96 / 0.97 in every configuration.

What the pilot shows:

- **Words-only search improves clearly.** Everyday-wording questions found first went from 0.20 to 0.33, and top-8 went from 0.72 to 0.78.
- **The shipped search barely changes.** The embeddings already bridge most of the gap between readers' words and the letters' words. Top-8 rose from 0.88 to 0.92, and first place stayed within ±2 questions, which is within noise on 102 questions.

The local model's questions for the same passages will be scored with `--only` once the generator has reached them.
