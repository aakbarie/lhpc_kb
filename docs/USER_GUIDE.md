# APL Search User Guide

Version 1.0, December 2026

---

## About this guide

This guide explains how to find answers in the DHCS All Plan Letters with
APL Search, how to read what it returns, and how to keep an installation
current. It is written for two readers:

- **Readers**, who search the letters: provider office staff, plan staff,
  compliance and policy analysts. Chapters 1 to 4.
- **Administrators**, who install and maintain the application. Chapters 5
  and 6, and Appendix A.

### Conventions

| Convention | Meaning |
| --- | --- |
| **Bold** | A label, link or button on the screen, as it appears |
| `Monospace` | Something you type, or a command run in a terminal |
| ❶ ❷ ❸ | A numbered callout. Each figure is followed by a legend for its numbers |
| *Note* | Information that helps you avoid a mistake |

The figures in this guide are taken from the application itself by
`docs/tools/capture_screenshots.R`, so they show the screens the software
has.

---

## 1. Overview

APL Search answers questions about the All Plan Letters (APLs) that the
California Department of Health Care Services (DHCS) issues to Medi-Cal
managed care plans. For each question it returns:

- a **statement**, when the question has a definite answer, such as whether
  a letter is still in force;
- the **passage** from the first letter that best matches the question, in
  DHCS's own words, with its page (read the page to confirm it answers);
- the **letters** that bear on the question, each marked current or
  superseded, with the pages worth reading.

APL Search does not write anything of its own unless you ask it to. A
written summary is available as an option (Chapter 4), and every citation
in it is checked.

*Note:* APL Search is a reading aid. The letters are the authority. Before
you act on a requirement, open the letter and read it.

---

## 2. Getting started

### 2.1 Opening APL Search

Open the address your administrator gave you, or `http://127.0.0.1:8130` if
APL Search runs on your own computer.

![Figure 2-1. The start screen](images/fig-2-1-start.png)

**Figure 2-1. The start screen**

| | |
| --- | --- |
| ❶ | **Search box.** Type a question or a letter number |
| ❷ | **Examples.** Select one to see the kind of question APL Search answers |
| ❸ | **Collection line.** How many letters are searchable, and the newest one |
| ❹ | **Status.** What this installation has, and what it lacks (Chapter 5) |

A grey line under the heading means some letters DHCS has issued are not
searchable yet. Everything else works; the line names the newest letter
missing. Select **Details** to see the full list.

### 2.2 A new installation

Before an administrator has built the letter index, APL Search still opens.
It says what is missing and how to fix it.

![Figure 2-2. A new installation](images/fig-2-2-fresh.png)

**Figure 2-2. A new installation**

| | |
| --- | --- |
| ❶ | **Reduced mode** banner: the components that are missing |
| ❷ | The notice shown where results would be |

Select **Details** to see each component and the command that builds it
(Figure 2-3).

![Figure 2-3. The Status panel on a new installation](images/fig-2-3-fresh-status.png)

**Figure 2-3. The Status panel on a new installation**

---

## 3. Searching

### 3.1 Asking a question

Type a question in the search box the way you would ask a colleague.
Results appear as you pause typing; press **Enter** or select **Search** to
search at once. Each search is kept in the browser's history, so **Back**
returns to the one before.

Questions that work well:

| Kind of question | Example |
| --- | --- |
| Status | `Is APL 21-012 still in effect?` |
| Lineage | `Which letter did APL 24-001 replace?` |
| A past date | `In 2019, which APL set threshold language standards?` |
| A requirement | `prior auth timeframes for urgent requests` |
| A program | `Who qualifies for Enhanced Care Management?` |
| A renamed program | `What are In Lieu of Services called now?` |
| A letter number | `23-032` or `APL 23-032` |

Common shorthand is understood: "prior auth", "NEMT", "ECM", "CS", "PCP",
"SNF" and about eighty others. Misspelled words are corrected against the words the
letters use.

### 3.2 Reading a response

![Figure 3-1. The response to a status question](images/fig-3-1-status-answer.png)

**Figure 3-1. The response to a status question**

| | |
| --- | --- |
| ❶ | **Statement.** The direct answer, from the letter catalog and the supersession record |
| ❷ | **Passage.** The sentence that best matches the question, with its letter and page. Select the citation to open the letter at that page |
| ❸ | **Current.** This letter is in force |
| ❹ | **Superseded by.** This letter has been replaced, and by which letter |
| ❺ | **Pages.** Other pages of the letter that match the question |

When a letter you name has been replaced, its replacement is listed first,
and the letter you named follows it, marked superseded.

### 3.3 Questions about a requirement

For a question about a requirement, there is usually no statement. The
response opens with the passage from the first letter that best matches the
question, and the words of your question are highlighted. It is the closest
sentence, not always the answer: open the page to read it in place.

![Figure 3-2. The response to a question about a requirement](images/fig-3-2-content-answer.png)

**Figure 3-2. The response to a question about a requirement**

| | |
| --- | --- |
| ❶ | The words of your question, highlighted in the passage |
| ❷ | The letter's issue date, and its relationship to other letters |
| ❸ | A passage from the letter's best-matching page |

### 3.4 Opening a letter

Select any letter number, citation or page number. The letter opens beside
the results at that page (Figure 3-3). It is DHCS's own copy, loaded from the
DHCS website, so it takes a few seconds and is always the letter as DHCS
publishes it. Select another page number to move within it, or another
letter to switch. If DHCS asks you to confirm you are a person, do it in the
frame, or select **Open on DHCS**.

![Figure 3-3. A letter open beside the results](images/fig-3-3-viewer.png)

**Figure 3-3. A letter open beside the results**

| | |
| --- | --- |
| ❶ | The letter and its title |
| ❷ | **Open on DHCS** opens the same page on the DHCS website, in a new tab |
| ❸ | The letter, from the DHCS website, at the cited page |

To close the letter, select **×** or press **Esc**. To open a letter in a
new tab directly, hold **Ctrl** (Windows) or **⌘** (Mac) as you select it.

### 3.5 Questions about the past

Name a year or a date in your question, and APL Search shows only the
letters that were in force then. The statement says so, and gives the date
the best letter stopped applying, if it has.

![Figure 3-4. A question about 2019](images/fig-3-4-as-of.png)

**Figure 3-4. A question about 2019**

| | |
| --- | --- |
| ❶ | "Showing letters in force in 2019", then the best match and how long it was in force |

### 3.6 A letter that does not exist

If you name a letter number DHCS has not issued, APL Search says so and
names the newest letter it knows of (Figure 3-5). It does not guess what
you meant.

![Figure 3-5. A letter number that does not exist](images/fig-3-5-unknown-letter.png)

**Figure 3-5. A letter number that does not exist**

### 3.7 Sharing a search

The address in your browser includes your question. Copy it and send it;
whoever opens it sees the same search. For example:

```
http://127.0.0.1:8130/?q=doula+services
```

### 3.8 When results are weak

If no passage is a close match, the response says "No letter speaks to this
directly." The letters listed are the nearest, but may not answer the
question.

If the question names something the letters never mention, such as another
state's program ("STAR+PLUS") or another agency ("OSHA"), the response says
so: "The letters never mention OSHA, so they may not cover this." The
nearest letters are still listed, without a quoted passage. DHCS All Plan
Letters cover Medi-Cal managed care only; Medicare, private insurance and
employment rules are outside them.

Either way, try:

- naming the program or benefit ("Community Supports", not "extra
  services");
- the term DHCS uses ("grievance", not "complaint");
- a letter number, if you know one.

### 3.9 Saying whether search was right

Under the quote, a row asks "Did search find the letter that answers
this?" Your answer is how search is tested against the questions people
really ask.

| Choice | When |
| --- | --- |
| **Yes** | The first letter, at the page shown, answers your question |
| **Right letter, wrong page** | Type the right page if you know it |
| **Another letter answers it** | Type its number, such as APL 23-032, and a page if you know it |
| **It shows a replaced letter** | Type the letter in force now, if you know it |
| **No letter answers this** | The letters do not cover your question |

A letter you name must be one APL Search lists, and a page must be one that
letter has; otherwise the form says so and keeps what you typed. To change
your answer, select **Change**. Your latest answer for a question is the one
that counts.

What you search, the letters you open and what you mark are kept on the
server to test search. A server can turn this off (`KB_REVIEWS=0`,
Appendix A).

---

## 4. Written answers (optional)

APL Search can ask a language model to write a short answer from the
passages it found. Search works the same with or without it.

### 4.1 Turning written answers on

Select **Answer settings** at the top of the page.

![Figure 4-1. Answer settings](images/fig-4-1-answer-settings.png)

**Figure 4-1. Answer settings**

| | |
| --- | --- |
| ❶ | **Off: search only**, **This server's model** (if the administrator set one up), or **My own provider and key** |
| ❷ | **Provider:** Ollama (on the server), OpenAI, Anthropic, Google Gemini or Microsoft Azure OpenAI |
| ❸ | **API key** for that provider. It is never shown again after you save |
| | With **Ollama**, choose from the models installed on the server; **Check the server again** refreshes the list |
| ❹ | What happens to your key and your question |

Select **Save**. APL Search checks the settings before it accepts them; if
something is missing, such as a key, it says what.

*Note:* With your own provider, your question and the passages are sent to
that provider. Your key is held only in this browser session's memory on
the server. It is not saved or logged, and it is gone when you close the
tab.

### 4.2 Reading a written answer

With written answers on, each response has a **Write a short answer**
button. Select it; the answer appears under the passage in a few seconds.

![Figure 4-2. A written answer](images/fig-4-2-written-answer.png)

**Figure 4-2. A written answer**

| | |
| --- | --- |
| ❶ | The model in use |
| ❷ | The answer. Each claim is followed by its letter and page |
| ❸ | The citation check: whether every citation matches a passage shown, which model wrote it, and how long it took |

If a citation does not match a passage, the check names it. Do not rely on
an uncited or unmatched claim.

---

## 5. Status and maintenance

### 5.1 The Status panel

Select **Status** to see each component and what its absence costs.

![Figure 5-1. The Status panel](images/fig-5-1-status.png)

**Figure 5-1. The Status panel**

| Component | Needed for | Built by |
| --- | --- | --- |
| Search index | Search | `fetch_all("dhcs_apl")`, then `ingest_all()` |
| Embedding model | Search by meaning | Ollama with `nomic-embed-text` |
| Second embedding model (optional) | Ranking the right letter first more often | `ollama pull embeddinggemma-2:270m-nvfp4-text`; `ingest_all()` builds and updates it |
| Sentence store (optional) | Speed: without it each search takes about a quarter of a second longer | `Rscript -e 'source("R/lanes.R"); build_sentences()'` (about 6 minutes); `ingest_all()` updates it |
| Letter graph | Current, superseded and retired status; replacements | `build_graph()` |
| Letter PDFs | Building and refreshing the index (letters open from the DHCS site) | `fetch_all("dhcs_apl")` |
| Newest letters | Searching the newest guidance | see 5.2 |
| Language model | Written answers (optional) | `.env` settings |

The panel re-checks itself every minute; select **Re-check** to check at
once after building a component. A language model named in `.env` that
cannot be used (no key, or not pulled) is shown as missing, though search
does not need it.

### 5.2 Adding new letters

DHCS publishes new letters on its website. APL Search fetches them from
the Internet Archive's copies, which can lag by weeks.

1. List the letters DHCS has published:
   `python3 scripts/refresh_apl_manifest.py`
2. Fetch the letters that are archived:
   `Rscript -e 'source("R/fetch.R"); fetch_all("dhcs_apl")'`
3. For any still missing, download the PDF from DHCS and save it in
   `data/inbox/`. Run step 2 again.
4. Index them: `Rscript -e 'source("R/ingest.R"); ingest_all()'`. This
   also brings the second model's vectors and the sentence store up to
   date, embedding only what is new.
5. Rebuild the graph: `Rscript -e 'source("R/graph.R"); build_graph()'`

APL Search notices the rebuilt index and graph on the next search; it does
not need restarting.

---

## 6. Troubleshooting

| Symptom | Cause | Remedy |
| --- | --- | --- |
| "Reduced mode. Missing: Search index" | The index has not been built | Section 5.2, steps 2 and 4 |
| Results match words only; "Search by meaning is unavailable right now" | Ollama is not running, lacks the model, or is not at `KB_OLLAMA_URL` | Start Ollama; `ollama pull nomic-embed-text`. Search retries after a minute |
| Letters show no status, and "cannot say whether … is still in effect" | The graph has not been built | `build_graph()` |
| A quote is marked "From a letter DHCS has since replaced" | The best passage is in a letter no longer in effect, usually because its replacement is not indexed yet | Read the replacement named; Section 5.2 adds it |
| A letter does not open; "This letter is not in the index yet" | DHCS lists it, but its PDF is not here | Section 5.2, step 3. The link opens it on the DHCS site meanwhile |
| **Write a short answer** is not shown | Written answers are off | Chapter 4 |
| "needs an API key" in Answer settings | No key for the chosen provider | Paste the key, or choose another provider |
| A written answer takes a minute or more | A local reasoning model is thinking at length | Leave `KB_CHAT_REASONING=none` (Appendix A) |
| The app will not start: "address already in use" | Another copy is running on that port | Stop it, or start on another port: `Rscript run.R 8140` |

---

## Appendix A. Settings

Settings are read from `.env` in the project folder. Copy `.env.example` to
`.env` to start. Every setting has a working default.

| Setting | Default | Purpose |
| --- | --- | --- |
| `KB_CHAT_PROVIDER` | `ollama` | Written answers: `ollama`, `openai`, `anthropic`, `google` or `azure` |
| `KB_CHAT_MODEL` | (empty) | The model; empty turns the server's model off |
| `OPENAI_API_KEY`, `ANTHROPIC_API_KEY`, `GEMINI_API_KEY`, `AZURE_OPENAI_API_KEY` | | Keys for the server's model |
| `GOOGLE_API_KEY` | | Accepted for Google when `GEMINI_API_KEY` is not set |
| `AZURE_OPENAI_ENDPOINT` | | Azure OpenAI resource address |
| `AZURE_OPENAI_API_VERSION` | `2024-10-21` | Azure OpenAI API version |
| `OPENAI_BASE_URL` | `https://api.openai.com/v1` | An OpenAI-compatible endpoint for the server's model |
| `KB_ALLOW_OWN_MODEL` | `1` | `0`, `false`, `no` or `off` stops readers bringing their own provider and key |
| `KB_CHAT_REASONING` | `none` | Reasoning effort for local models |
| `KB_EMBED_PROVIDER`, `KB_EMBED_MODEL` | `ollama`, `nomic-embed-text` | The embedder; changing it means rebuilding the index |
| `KB_OLLAMA_URL` | `http://localhost:11434` | Where Ollama runs |
| `KB_EMBED_MODEL_2` | `embeddinggemma-2:270m-nvfp4-text` | A second embedding model searched alongside the first; `none` for one model only |
| `KB_OLLAMA_MODELS` | (all) | Names or name prefixes, comma-separated, of the Ollama models readers may pick for written answers |
| `KB_USE_BM25` | `1` | Keyword search alongside search by meaning |
| `KB_GRAPH_SPREAD` | `0` | Weight of ranking by the citation graph (off as shipped; see the README's measurements) |
| `KB_GRAPH_TAU`, `KB_GRAPH_SLICE`, `KB_GRAPH_FORWARD` | `0` | Time in that graph ranking: links that weaken over the years, only letters in force at the question's date, activation forward in time only. Off; measured no better (`eval/graph`) |
| `KB_EMBED_BATCH` | `64` | Passages embedded per request while indexing |
| `KB_PLAN_IN_CONTEXT` | `1` | Prefix each passage with its letter's number and title before embedding |
| `KB_STORE` | `data/lhpc.ragnar.duckdb` | The index file, if kept elsewhere |
| `KB_APL_MIRROR` | | A local folder of letter PDFs to copy instead of downloading |
| `KB_VIEWER` | `auto` | Where a letter opens: `auto`, the copy in the data folder when this server has the PDFs and DHCS's own copy when it has none; `local`, only the data folder's copies, for a network that cannot reach dhcs.ca.gov or an app that embeds the page; `dhcs`, always DHCS's copy |
| `KB_APL_INBOX` | `data/inbox` | Where to save letters downloaded by hand |
| `LHPC_DATA_DIR` | `data` | Where the index, graph and PDFs are kept |
| `KB_VECTORS_IN_MEMORY` | `1` | Hold each embedding model's passage vectors in memory (about 70 MB per model), so a search scans them in 5 ms instead of 19; `0` on a host short of memory |
| `KB_REVIEWS` | `1` | Keep each question, the letters shown and opened, and readers' verdicts, to test search on real questions; `0` keeps nothing and hides the verdict row |
| `KB_REVIEW_DIR` | `data/reviews` | Where that log is kept |

## Appendix B. Glossary

| Term | Meaning |
| --- | --- |
| APL | All Plan Letter: guidance DHCS issues to all Medi-Cal managed care plans |
| Superseded | Replaced by a later letter. A superseded letter no longer applies, except to the period it covered |
| Retired | Withdrawn by DHCS with no replacement named; DHCS marks these "RETIRED" in the title |
| In force | Issued, and not yet superseded, on a given date |
| MCP | Managed care plan |
| Passage | A run of text from one page of a letter |
| Embedding model | The model that turns text into numbers, so that passages can be compared by meaning |
| Language model | The model that writes an optional summary. Not used for search |
