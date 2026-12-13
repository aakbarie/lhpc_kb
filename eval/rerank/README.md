# Fixing search on the harder question set

The harder set ([eval/hard](../hard/README.md)) showed the search ranking the
right letter first 41% of the time on questions written the way staff ask,
with a quote that held the answer 17% of the time and no out-of-scope
question ever declined. This folder holds the experiments behind the fix.
The research behind them is summarised in the project's research report
(kept outside the repository); every gain below was measured here, because
no published work covers lay questions over Medi-Cal policy letters.

All numbers are on the 102 answerable questions of the harder set (strict:
the letter the question was written from; lenient: also letters a judge
found answer it), checked against the original 43 so that nothing that
worked before breaks.

## What was wrong: the fusion, not the models

Search fused its lanes with reciprocal rank fusion at k = 60, the textbook
default. At that k a letter's score barely depends on its rank: first place
in the vector lane is worth 2/61, twentieth 2/80, while a single
twentieth-place appearance in a keyword lane adds 1/80. Three weak keyword
agreements outvoted the vector lanes' first choice, and title BM25 in
particular took first place from 19 questions and gave it to 4.

Hard set, strict, except the last column; "original" is the first-place
rate on the original 43 questions.

| Configuration | first | top 3 | top 8 | MRR | first (lenient) | original |
| --- | --- | --- | --- | --- | --- | --- |
| Before (titles, k = 60, nomic only) | 0.41 | 0.60 | 0.80 | 0.53 | 0.45 | 0.95 |
| No title lane | 0.38 | 0.66 | 0.83 | 0.53 | 0.45 | 0.95 |
| No title lane, + EmbeddingGemma | 0.44 | 0.74 | 0.89 | 0.60 | 0.52 | 0.95 |
| ... k = 30 | 0.53 | 0.78 | 0.87 | 0.66 | 0.62 | 0.95 |
| ... k = 20 | 0.59 | 0.78 | 0.87 | 0.70 | 0.65 | 0.95 |
| **... k = 10 (shipped)** | **0.63** | **0.79** | **0.87** | **0.72** | **0.68** | **0.95** |
| ... k = 5 | 0.66 | 0.81 | 0.87 | 0.74 | 0.71 | 0.95 |
| k = 10, titles back at 0.5 | 0.63 | 0.79 | 0.87 | 0.72 | 0.68 | 0.95 |
| k = 10, passage BM25 at 0.5 | 0.65 | 0.79 | 0.86 | 0.73 | 0.71 | 0.95 |
| k = 10, + nomic with prefixes | 0.64 | 0.77 | 0.88 | 0.72 | 0.69 | 0.95 |
| k = 10, nomic only (no second model) | 0.54 | 0.74 | 0.83 | 0.65 | 0.60 | 0.95 |

Three changes, each simple: titles stop voting (they still keep a question
from being called a weak match), EmbeddingGemma 270M votes alongside
nomic-embed-text, and the fusion constant drops to 10. The original set does
not move at any setting. A smaller k does a little better still on this set,
but each step down gains less, and k = 10 leaves room for the lanes to agree;
it was not tuned beyond that. Without the second model (an installation that
has not pulled it), search still ranks better than before: 0.54 first
against 0.41.

The gain is not one author's wording, or one kind of question. First
place, before and with the three changes (`by_author.R`):

| | Questions | Before | k = 20 | **k = 10** | k = 5 |
| --- | --- | --- | --- | --- | --- |
| Care coordinator and call centre | 34 | 0.35 | 0.62 | **0.65** | 0.71 |
| Front office and billing | 35 | 0.43 | 0.54 | **0.57** | 0.60 |
| Health plan staff | 33 | 0.45 | 0.61 | **0.67** | 0.67 |
| Lay wording | 30 | 0.27 | 0.53 | **0.57** | 0.60 |
| A fact (how many days, which form) | 20 | 0.45 | 0.60 | **0.70** | 0.75 |
| Keywords | 15 | 0.47 | 0.60 | **0.67** | 0.73 |
| Acronyms | 11 | 0.55 | 0.91 | **0.91** | 0.91 |
| A past date ("in 2016") | 13 | 0.46 | 0.46 | **0.46** | 0.54 |
| Typos | 8 | 0.50 | 0.50 | **0.50** | 0.50 |
| A scenario | 5 | 0.40 | 0.60 | **0.60** | 0.40 |

Every author and every style gains or holds. k = 5 does better on most
rows but loses two of the five scenario questions, which is why the
shipped value is 10 rather than whatever scores best here.

## A reranker did not help

The research's first recommendation after the fusion was a small CPU
cross-encoder. The one already on this machine,
`cross-encoder/ms-marco-MiniLM-L-6-v2` (22M parameters), scored every
candidate passage (the first 60 of each lane, about 150 per question;
the target letter is among them for 98 of 102 questions). Each letter
took its best passage's score.

| On top of the fixed search (k = 20) | first | top 3 | top 8 | MRR |
| --- | --- | --- | --- | --- |
| Search alone | 0.59 | 0.78 | 0.87 | 0.70 |
| Reranker alone, first 10 letters | 0.41 | 0.67 | 0.89 | 0.58 |
| Reranker alone, first 20 | 0.37 | 0.64 | 0.90 | 0.55 |
| Fused with search, reranker at 0.5, first 10 | 0.56 | 0.79 | 0.89 | 0.69 |
| Fused, at 1.0, first 10 | 0.52 | 0.80 | 0.89 | 0.67 |
| Fused, at 1.0, first 20 | 0.53 | 0.79 | 0.91 | 0.67 |

It ranks worse than search alone, and fused it costs first places for a
point or two of top 8. Its best passage of the target letter was on the
answer's page 41% of the time, against 39% for search's own choice. It
took about 4 s per question for 150 passages on an Apple M4 (torch, four
threads), which a small server would not bear.

It was trained on web search queries (MS MARCO); questions about Medi-Cal
policy letters are far from them, and the research found no evidence for
any off-the-shelf reranker on regulatory text. A reranker fine-tuned on
questions written from the letters themselves is the way to find out
whether one can help (see the research report's section on synthetic
questions); this one is not shipped.

Its scores do not separate out-of-scope questions either: a threshold
that flags 6 of the 8 unanswerable questions also flags 34 of the 102
answerable ones.

## The quote

Scored as `eval/run_eval.R` scores it, on the 102 questions: the quote is
from the letter the question was written from, on the answer's page, and
holds at least 60% of the answer's words; "a letter that answers" also
counts letters a judge found answer the question. Median time is the whole
search, quote included.

| | From the right letter | On the answer's page | Holds the answer | From a letter that answers | Median |
| --- | --- | --- | --- | --- | --- |
| Before | 0.44 | 0.23 | 0.19 | 0.52 | 316 ms |
| New ranking, quote as before (top three letters, one passage each) | 0.53 | 0.25 | 0.20 | 0.59 | 357 ms |
| New ranking, first letter's three best passages | 0.63 | 0.31 | 0.21 | 0.68 | 368 ms |
| New ranking, top two letters, two passages each | 0.67 | 0.29 | 0.21 | 0.72 | 438 ms |
| **Shipped** (first letter's three passages, memo headings excluded) | **0.63** | **0.31** | **0.21** | **0.68** | **370 ms** |

The quote now always comes from the letter listed first: the right letter
and the right page more often, and a response that reads as one thing.
Three smaller fixes. A question about a past date no longer discounts a
letter that was in force on that date because it has since been replaced.
A letter's memo heading ("ALL PLAN LETTER 22-008 SUPERSEDES ... TO: ALL
MEDI-CAL MANAGED CARE HEALTH PLANS SUBJECT: ...") is never quoted. A table
flattened into one long run of text (30 words or more, under 8% small words
such as "the" and "must") competes at a discount: tables quote badly, but
the timely access standards, for one, are stated only in a table, so they
are not excluded outright.

Whether the quote holds the answer barely moved, and `quote_lab.R` shows
why. Among the sentences of the first letter's three best passages and
the second letter's two, one holds the answer for 59% of questions (69%
counting its neighbours), but every cheap way of choosing found it about a
quarter of the time:

| Choosing the sentence | Holds the answer |
| --- | --- |
| nomic similarity + 0.3 word overlap (shipped) | 0.25 |
| EmbeddingGemma similarity instead | 0.26 |
| Both models | 0.27 |
| Averaged with the neighbouring sentences | 0.25 |
| A bonus for numbers and dates on "how many days" questions | 0.23 |
| The cross-encoder above, on each sentence | 0.29 |
| The cross-encoder on each sentence with its neighbours | 0.12 |

The gap between 0.25 and 0.59 is the task an extractive reader (a model
trained to find the answer in a passage) is for; none of the ones the
research found has been tested on regulatory text, and trying one means
downloading it. Until then the quote box is what it says it is: the best
matching sentence, with its page, to be checked against the letter.

## Out-of-scope questions

Neither the vector distance nor the reranker's score separates a question
the letters cannot answer from one they can (the unanswerable questions'
best distances, 0.30 to 0.44, overlap the answerable ones', median 0.33).
What does separate many of them is simpler: they name something the
letters never mention. Another state's program, another agency, another
insurance scheme.

Search now looks for words typed as names (with a capital mid-sentence, or
in capitals throughout at the start of one) that appear nowhere in the
letters, checked against every word the letters use, however rarely. When
it finds one, the response says so ("The letters never mention TRICARE, so
they may not cover this. The closest letters are below."), still lists
the closest letters, and holds back the quote box, which would otherwise
look like an answer.

| | Unanswerable flagged | Answerable flagged |
| --- | --- | --- |
| Harder set | 4 of 8 (STAR+PLUS, OSHA, TRICARE, COBRA) | 0 of 102 |
| Original set | 1 of 2 (Texas) | 0 of 43 |

The four it misses (the Part D late enrollment penalty, dental implants,
the ACA employer penalty, jury duty) use words the letters do use; those
need a model of what the letters cover, and more than 8 examples to fit
one. The unanswerable questions were written with terms the letters lack
in mind, so real traffic will flag fewer than half.

## Reproduce

| Script | What it does |
| --- | --- |
| `grid.R`, `grid_k.R` | Search configurations on both sets, side by side |
| `by_author.R` | Whether a gain holds for each author and question style |
| `dump_candidates.R`, `score_ce.py`, `eval_ce.R` | Candidate passages from every lane, scored by a cross-encoder, and measured on top of search |
| `eval_quote.R`, `quote_lab.R`, `quote_ce.R` | The quote box, end to end and offline, and the cross-encoder as its sentence picker |

`score_ce.py` needs Python with `torch` and `transformers` and a
cross-encoder already in the local Hugging Face cache; it downloads nothing.
