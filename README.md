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
  quoted.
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
| Understand | Expands shorthand ("prior auth", "NEMT"), corrects spelling against the letters' own vocabulary, reads letter numbers and past dates ("in 2019") |
| Meaning | Embeds the question (nomic-embed-text, local) and scans all 12,118 passages exactly: about 25 ms, so no approximate index |
| Words | BM25 over letter titles and over passages, as one SQL query on DuckDB's full-text index (6 ms) |
| Fuse | Reciprocal rank fusion of the lanes |
| Currency | The supersession graph (160 edges, read from DHCS's own titles) demotes a replaced letter when its replacement is in the index, and follows a superseded letter with its replacement |
| As of | A question about a past date sees only the letters in force then |
| Pins and programs | A named letter is pinned; a program map answers renamings ("In Lieu of Services" are now Community Supports) and replacements |
| Pages | Letters are collapsed to their best page; the response quotes the best sentence from the top three letters' pages, cited at the page it is on, and says so when its letter has been replaced or retired |

A statement heads the response when the catalog and graph answer outright:
"APL 21-012 is no longer in effect. It was superseded by APL 23-032 on
December 22, 2023." or "There is no APL 26-099. The newest letter DHCS lists
is APL 26-021."

## Measured

On 43 answerable questions with known answers (status, lineage, as-of and
content questions, from an earlier APL agent project), plus two that no
letter answers. Each row adds one stage to the row above; the last rows take
one away or try an alternative.

| Configuration | hit@1 | recall@3 | recall@8 | MRR |
| --- | --- | --- | --- | --- |
| Vector search alone | 0.42 | 0.82 | 0.90 | 0.63 |
| + title BM25 | 0.42 | 0.81 | 0.90 | 0.62 |
| + passage BM25 | 0.47 | 0.78 | 0.90 | 0.64 |
| + pinned letters | 0.60 | 0.82 | 0.92 | 0.73 |
| + currency and as-of | 0.93 | 0.90 | 0.92 | 0.93 |
| **+ program map (shipped)** | **0.95** | **0.95** | **0.96** | **0.97** |
| Shipped, without passage BM25 | 0.95 | 0.95 | 0.95 | 0.97 |
| Shipped, + graph spreading at 0.25 / 1.0 | 0.93 / 0.91 | 0.95 | 0.96 | 0.95 / 0.94 |
| Shipped, nomic with its task prefixes | 0.95 | 0.95 | 0.96 | 0.96 |
| Shipped, EmbeddingGemma 270M | 0.95 | 0.95 | 0.97 | 0.97 |
| Shipped, all three embeddings fused | 0.95 | 0.95 | 0.96 | 0.97 |

Median 290 ms per question on the development Mac (Apple silicon), 361 ms
at worst, with the query embedded locally. Most of it (about 200 ms) is
choosing the quoted sentence, which embeds the candidate sentences from three
pages; the ranking itself takes under 70 ms.

These questions came from an earlier project and use DHCS's own words, so
they suit the search well. A harder set ([eval/hard](eval/hard/README.md))
has 102 questions written the way clinic, call-centre and plan staff ask, each
answer tied to its page, sharing 10% of their words with the letter's title
against 55% here. On it the shipped search ranks the right letter first 41%
of the time (45% counting other letters judged to answer), finds it in the
first eight 80% of the time, and the quote contains the answer 17% of the
time. Title BM25, which costs nothing above, takes first place away from 19
of those questions; fusing more embedding models helps.

What the numbers say:

- **Currency is most of the gain.** Vector search alone finds the right
  letter in its top 8 nine times in ten, but ranks it first under half the
  time, because the replaced letter usually says the same thing in older
  words.
- **Graph spreading did not help.** Personalised PageRank over the citation
  and supersession graph never beat the shipped ranking, and hurt at larger
  weights. It is off; the graph does its work through the explicit currency
  rules instead.
- **The embedder is not the limit.** Two other setups rank better on their
  own (0.47 and 0.49 hit@1 against 0.42), but with the rest of the pipeline
  all three reach 0.95, and fusing them changes nothing. Telling a better
  embedder or a different search engine apart needs a harder question set.
- **Passage BM25 is cheap insurance.** It lifts vector search alone, and
  adds nothing once currency and pins are on, on this set. It stays on: it
  costs about 10 ms, and exact identifiers such as form numbers and code
  sets, which these questions barely test, are where keyword search is
  strongest.

The set is small, and the program map was written with some of these
questions in view, so treat the last rows as an upper bound. To reproduce:
`Rscript eval/run_eval.R`.

## Run it

R 4.3 or later and [Ollama](https://ollama.com) with `nomic-embed-text`.

```bash
Rscript install.R --all              # packages for the app and the build pipeline, then a readiness report
ollama pull nomic-embed-text
Rscript -e 'source("R/fetch.R"); fetch_all("dhcs_apl")'   # letters, from the Internet Archive
Rscript -e 'source("R/ingest.R"); ingest_all()'           # page-anchored passages, embedded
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
plans/programs.yml    program map: renamings, replacements, components
eval/                 questions with known answers, and the evaluation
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
fetched from the Internet Archive's copies. 28 letters DHCS lists have not
been archived yet; the Status panel names them, and they can be added by
saving the PDFs into `data/inbox/`.

APL Search is a reading aid, not legal or compliance advice. The letters
themselves are the authority.
