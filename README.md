# APL Search

Search for California's Medi-Cal All Plan Letters (APLs), down to the page.
Ask a question the way you would ask a colleague. The answer is the letter
that applies, whether that letter is still in force, the sentence that
answers you, and the page to open. No language model is needed for any of
it.

![APL Search answering "Is APL 21-012 still in effect?": the statement, the passage that answers it, and the replacing letter open at the cited page](docs/images/hero.png)

DHCS has issued nearly 500 APLs since 2013, and many have been replaced
several times over. A provider's office or a plan's call centre needs three
things in the minute it has:

- **The letter in force**, not the one a search engine ranks first. A
  question about APL 21-012 should be told that APL 23-032 replaced it, and
  see 23-032 first.
- **DHCS's own words**, with the page, so the answer can be checked and
  quoted. A letter opens beside the results as DHCS publishes it, loaded
  from the DHCS website at the cited page.
- **Nothing made up.** Search never generates text. Turning on a written
  answer is the reader's choice, and every citation in one is checked
  against the passages.

## How a question is answered

The design follows a production policy search built for a health plan's
member services team, adapted to a corpus where currency and supersession
are the hard part. Each stage was added only if it moved the evaluation
(below).

| Stage | What it does |
| --- | --- |
| Understand | Expands shorthand ("prior auth", "NEMT"), corrects spelling against the letters' own vocabulary, reads letter numbers and past dates ("in 2019"), and notes names the letters never mention ("TRICARE", "OSHA"), which the response then says |
| Meaning | Embeds the question with two local models (nomic-embed-text and EmbeddingGemma 270M) and scans all 12,118 passages exactly with each, as one matrix product over vectors held in memory (5 ms a model), so no approximate index |
| Words | BM25 over passages, as one SQL query on DuckDB's full-text index (6 ms). Title matches no longer vote (they cost more first places than they won) but still keep a question from being called a weak match |
| Fuse | Reciprocal rank fusion of the lanes, with a small constant (k = 10) so a lane's first places count for more than many weak agreements |
| Currency | The supersession graph (160 edges, read from DHCS's own titles) demotes a replaced letter when its replacement is in the index, and follows a superseded letter with its replacement |
| As of | A question about a past date sees only the letters in force then |
| Pins and programs | A named letter is pinned; a program map answers renamings ("In Lieu of Services" are now Community Supports) and replacements |
| Pages | Letters are collapsed to their best page; the response quotes the best sentence from the first letter's three best passages, cited at the page it is on, and says so when its letter has been replaced or retired. Every sentence that can be quoted is embedded ahead of time (the sentence store), so choosing the quote takes 8 ms |

A statement heads the response when the catalog and graph answer outright:
"APL 21-012 is no longer in effect. It was superseded by APL 23-032 on
December 22, 2023." or "There is no APL 26-099. The newest letter DHCS lists
is APL 26-021."

## Measured

Two question sets. The harder one ([eval/hard](eval/hard/README.md)) has 102
questions written the way clinic, call-centre and plan staff ask, each
answer tied to its page; they share 10% of their words with the letter's
title. The original 43 come from an earlier project and use DHCS's own
words (55% shared with the title); every configuration below now scores
0.95 on them, so they guard against breaking what worked, and the harder
set tells configurations apart. Each row adds one stage to the row above;
the rows below the shipped one change one thing.

| Harder set (102 questions) | first | top 3 | top 8 | MRR |
| --- | --- | --- | --- | --- |
| Vector search alone (nomic-embed-text) | 0.42 | 0.68 | 0.76 | 0.54 |
| + EmbeddingGemma 270M | 0.46 | 0.74 | 0.83 | 0.61 |
| + passage BM25 | 0.54 | 0.78 | 0.83 | 0.66 |
| + normalise | 0.56 | 0.78 | 0.83 | 0.67 |
| + named letters pinned | 0.56 | 0.77 | 0.86 | 0.67 |
| + currency and as-of | 0.63 | 0.80 | 0.88 | 0.73 |
| **+ program map (shipped)** | **0.63** | **0.80** | **0.88** | **0.73** |
| Before this change (title BM25 voting, k = 60, nomic only) | 0.41 | 0.60 | 0.80 | 0.53 |
| Shipped, with title BM25 voting | 0.62 | 0.80 | 0.88 | 0.72 |
| Shipped, fusion at k = 60 | 0.45 | 0.75 | 0.90 | 0.61 |
| Shipped, nomic only (second model not pulled) | 0.55 | 0.75 | 0.84 | 0.66 |
| Shipped, without passage BM25 | 0.63 | 0.80 | 0.87 | 0.72 |
| Shipped, + nomic with its task prefixes | 0.64 | 0.78 | 0.89 | 0.73 |

Counting other letters a judge found answer the question, the shipped
search ranks one first 68% of the time and in the top three 83%. The
response links the answer's page 62% of the time (49% before); the quote
comes from the right letter 63% of the time (41%), from the answer's page
31% (21%), and holds the answer 21% (17%). Four of the 8 questions no
letter answers are now declined, each because it names something the
letters never mention ("STAR+PLUS", "OSHA", "TRICARE", "COBRA"), and no
answerable question on either set is.

| Original set (43 questions) | first | top 3 | top 8 | MRR |
| --- | --- | --- | --- | --- |
| Vector search alone | 0.42 | 0.82 | 0.90 | 0.63 |
| + currency and as-of (all stages above it) | 0.93 | 0.92 | 0.92 | 0.93 |
| **Shipped** | **0.95** | **0.96** | **0.96** | **0.97** |
| Before this change | 0.95 | 0.95 | 0.96 | 0.97 |

Median 74 ms per question on the development Mac (Apple silicon), p90 83 ms,
140 ms at worst, with both embeddings computed locally; it was 366 ms. Of
that, about 34 ms is embedding the question with the two models, and a
question asked again reuses its vectors. Choosing the quote used to embed
its 25 to 30 candidate sentences while the reader waited (260 ms); the
sentence store holds all 38,191 of them, looked up by hash in under a
millisecond. The vector scans moved from DuckDB (19 ms a model) to memory
(5 ms). Rankings and quotes are identical on both question sets.

What the numbers say:

- **The fusion was the problem, not the models or the engine.** Reciprocal
  rank fusion at the textbook k = 60 let a few weak keyword agreements
  outvote the vector lanes' first choice; at k = 10, with titles no longer
  voting and a second embedding model, the right letter comes first 63%
  of the time instead of 41%, for every author and every style of question
  ([eval/rerank](eval/rerank/README.md)).
- **Currency is still worth the most once a candidate is found.** It is the
  largest single step on both sets, because a replaced letter usually says
  the same thing in older words.
- **A reranker did not help, yet.** An off-the-shelf cross-encoder
  (MiniLM, trained on web searches) ranked worse than search alone and
  took 4 s a question on CPU. One fine-tuned on these letters might.
- **The quoted sentence is the weakest part.** A sentence that holds the
  answer is among the candidates for 59% of questions, but no cheap way of
  choosing finds it more than about a quarter of the time. The quote box
  shows the best-matching sentence and its page, to be checked.
- **The graph works through the currency rules, not through spreading,
  with or without time.** Personalised PageRank over the citation and
  supersession links ranks 2 more harder-set questions first and none
  fewer, too few to tell; giving it time (links that weaken over the years,
  gains only for letters in force at the question's date, spreading forward
  in time only) did no better. 27 of the 33 questions it misses have no
  link to the letter ranked first, so spreading cannot reach them. It is
  off; [eval/graph](eval/graph/README.md) has the measurements and the
  switches to try again.

To reproduce: `Rscript eval/run_eval.R`, `Rscript eval/run_eval.R --set hard`, and for the graph, `Rscript eval/graph/time_grid.R`.

## Run it

R 4.3 or later and [Ollama](https://ollama.com) with `nomic-embed-text` (and, optionally, `embeddinggemma-2:270m-nvfp4-text`).

```bash
Rscript install.R --all              # packages for the app and the build pipeline, then a readiness report
ollama pull nomic-embed-text
ollama pull embeddinggemma-2:270m-nvfp4-text   # optional second model; search is better with it
Rscript -e 'source("R/fetch.R"); fetch_all("dhcs_apl")'   # letters, from the Internet Archive
Rscript -e 'source("R/ingest.R"); ingest_all()'           # page-anchored passages, embedded (both models)
Rscript -e 'source("R/graph.R"); build_graph()'           # supersession and citation graph
Rscript run.R                        # http://127.0.0.1:8130
```

The app starts whatever is missing, and says what is missing and how to fix
it, in a banner and a Status panel. On a fresh clone it runs, explains that
there is no index yet, and lists the three commands above.

A search can be shared as a link: `http://127.0.0.1:8130/?q=doula+services`.

The [User Guide](docs/USER_GUIDE.md) covers reading a response, written
answers, keeping the letters current, and troubleshooting.
`Rscript docs/tools/build_guide.R` builds a printable edition.

## Written answers, with any model

Search stands alone. Answer settings add a button that writes three to six
sentences from the passages search found, citing each as (APL 23-032, page
4). A citation that does not match a passage shown is flagged.

| Provider | Setting |
| --- | --- |
| Ollama, on the server | `KB_CHAT_PROVIDER=ollama`, `KB_CHAT_MODEL=<model>` |
| OpenAI | `openai`, `OPENAI_API_KEY` |
| Anthropic | `anthropic`, `ANTHROPIC_API_KEY` |
| Google Gemini | `google`, `GEMINI_API_KEY` |
| Microsoft Azure OpenAI | `azure`, `AZURE_OPENAI_API_KEY`, `AZURE_OPENAI_ENDPOINT` |

A reader can also bring their own provider and key from the browser. The key
stays in that session's memory, is never written or logged, and goes only to
the provider chosen. A shared server can switch this off with
`KB_ALLOW_OWN_MODEL=0`.

## Learning from use

The question sets above were written by people who knew the letters.
Readers ask differently, so the app keeps what they ask and lets them say
whether the answer was right. This is the first step of a learning loop
modelled on a production policy search, which ranks with a memory of past
questions, the page that actually answered and popularity. Those reward
whatever already ranks first, and a prior can only be tested on questions
it was not built from, so the order here is: capture, grow a held-out set,
then try each prior against it. Nothing in ranking changes yet.

- **Kept.** Each question; the letters and pages shown and how long search
  took; the letters opened; and a verdict, if the reader gives one, under the response: *Yes*,
  *Right letter, wrong page*, *Another letter answers it*, *It shows a
  replaced letter*, *No letter answers this*. One JSON line per event, in
  `data/reviews/`. `KB_REVIEWS=0` turns it all off.
- **Learned from.** Only verdicts, never silence or opens, under three
  rules: a "wrong" with nothing put in its place is not a label; readers who
  disagree cancel out and are reported; a correction (the miss no log can
  show) is kept apart as the most valuable record.
- **Used.** `Rscript eval/reviewed/build.R` folds verdicts into a question
  set in the harder set's format, and reports search time as readers saw
  it and the questions nothing answered well.
  `Rscript eval/run_eval.R --set reviewed` scores search on it. See
  [eval/reviewed](eval/reviewed/README.md).

## Footprint

The index is 160 MB, the letters 162 MB, and the app uses about 400 MB of
memory once loaded. The embedding model is small enough to run on a CPU.
That fits a small cloud server; hosting is the next step, and is not yet
measured.

## Repository

```
app/                  the Shiny app (app.R, www/app.js, www/app.css)
R/search.R            question understanding, retrieval lanes, fusion, currency, statements
R/answer.R            optional written answer and citation check
R/config.R            settings, embedder and language-model providers
R/readiness.R         what is present, what is missing, how to fix it
R/fetch*.R            letter acquisition (Internet Archive, DHCS manifest)
R/ingest.R            PDF to page-anchored passages in DuckDB (ragnar)
R/graph.R             supersession and citation graph
R/reviews.R           question log, readers' verdicts and the rules that fold them into labels
plans/programs.yml    program map: renamings, replacements, components
eval/                 questions with known answers, and the evaluation (eval/reviewed: readers' own)
tests/                unit tests and end-to-end checks on the built index
docs/                 user guide, figures, and the multi-plan pipeline write-up
```

The retrieval code began as a knowledge base for all 17 Local Health Plans
of California member plans. That acquisition pipeline and what the policy
graph showed about retrieval are in
[docs/policy-graph.md](docs/policy-graph.md).

## Tests

```bash
Rscript tests/run.R
```

Unit tests for question understanding, letter-number parsing, citation
checks and provider settings run anywhere. End-to-end checks run on the
built index and are skipped without it: a superseded letter's question
leads with its replacement, a question about 2019 never returns a later
letter, and a letter number that does not exist is said not to exist.

## Data

The letters are public documents from the
[California Department of Health Care Services](https://www.dhcs.ca.gov/formsandpubs/Pages/AllPlanLetters.aspx),
fetched from the Internet Archive's copies to build the index. A server with
those PDFs opens each letter from its own copy, so the letter loads wherever
the page does, including inside an app that embeds it. A server without them
opens DHCS's own copy from dhcs.ca.gov, and needs the PDFs only to build or
refresh the index (`KB_VIEWER=dhcs` or `local` fixes the choice). 28 letters DHCS lists have
not been archived yet; the Status panel names them, and they can be added by
saving the PDFs into `data/inbox/`.

APL Search is a reading aid, not legal or compliance advice. The letters
themselves are the authority.
