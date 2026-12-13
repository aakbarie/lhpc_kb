# The harder question set

The original evaluation set (`eval/questions.csv`, 45 questions from the
earlier apl_agent project) uses DHCS's own words: "What are the requirements
for the Initial Health Appointment?" Search ranks the right letter first for
95% of it, which leaves no room to show whether a change helps. Acceptance
testing found that staff ask differently: "can a member keep seeing their
old doctor" does not reach the continuity-of-care letter.

This set is written the way staff ask, and each answer is tied to a page.

## How it was built

1. **Answers first.** `sample_passages.R` picks 104 passages, each from a
   different letter, seeded so a rerun picks the same ones: 90 from letters
   in effect (50 issued 2019 or later, 40 earlier) and 14 from replaced
   letters, each with a date inside its time in effect. A passage is two to
   four consecutive sentences from one PDF page that state a requirement.
   So every question's letter and page are known before the question exists,
   and do not depend on what search returns.
2. **Questions second, by authors who never saw the search.** Three authors,
   each in a role (clinic front office and billing; care coordinator and
   call centre; health plan provider relations and compliance), wrote one
   question per passage in an assigned style:

   | Style | What it tests |
   | --- | --- |
   | lay | plain English describing the situation, with no program names |
   | keyword | one to four words typed into a search box |
   | acronym | shop talk: ECM, NEMT, CBAS, SNF, TAR, 834 file |
   | fact | asks for the number, deadline or responsible party |
   | typo | typed in a hurry, with misspellings |
   | scenario | a few sentences about a real case, then the question |
   | as_of | what applied at a past date |

   They were told not to reuse the letter's title or the passage's
   distinctive phrases, and could mark a passage unusable.
3. **Checked against the PDFs.** `build_questions.R` keeps a question only
   when the author's answer quote is in the passage and on the cited page of
   the PDF, and the question does not name a letter.
4. **Unanswerable questions.** Eight that no letter answers, their key terms
   absent from the corpus. Two are close to Medi-Cal on purpose (the Part D
   late enrollment penalty, dental implants).
5. **Questions with more than one right answer.** Some questions are also
   answered by a letter other than the one the passage came from. Where the
   shipped search ranks another letter first or in the top three, a judge
   who sees only the question and that letter's best page decides whether
   it answers the question too (`judgments.csv`). Scores are reported both
   strictly (the passage's letter only) and leniently (any letter judged to
   answer it).

## Running it

    Rscript eval/run_eval.R --set hard           every configuration
    Rscript eval/run_eval.R --set hard --quick   the shipped one only

Besides the letter scores, the harder set reports whether the answer page is
among the page links shown, and whether the quote at the top comes from the
answer's letter, from its page, and contains the answer.

## After the fix

The results below are the search this set was built to test. The fix they
led to ([eval/rerank](../rerank/README.md)) changed the fusion (k = 10,
titles no longer voting, a second embedding model), where the quote is
drawn from, and added a notice for questions that name something the
letters never mention:

| Measure | Before | After |
| --- | --- | --- |
| Right letter first (strict / lenient) | 0.41 / 0.45 | 0.63 / 0.68 |
| Right letter in the first three (strict / lenient) | 0.60 / 0.66 | 0.80 / 0.83 |
| Right letter in the first eight | 0.80 | 0.88 |
| MRR (strict / lenient) | 0.53 / 0.57 | 0.73 / 0.76 |
| Answer's page linked | 0.49 | 0.62 |
| Quote from the right letter / page / holds the answer | 0.41 / 0.21 / 0.17 | 0.63 / 0.31 / 0.21 |
| Unanswerable questions declined | 0 of 8 | 4 of 8 |
| Answerable questions wrongly declined | 0 of 102 | 0 of 102 |
| Original set, right letter first | 0.95 | 0.95 |

## Results, December 13, 2026 (before the fix)

102 answerable questions (two passages were marked unusable), 8 unanswerable.
On average 10% of a question's words are in its letter's title, against 55%
in the original set.

**Shipped search.**

| Measure | Original set | Harder set, strict | Harder set, lenient |
| --- | --- | --- | --- |
| Right letter first | 0.95 | 0.41 | 0.45 |
| Right letter in the first three | 0.95 | 0.60 | 0.66 |
| Right letter in the first eight | 0.96 | 0.80 | |
| MRR | 0.97 | 0.53 | 0.57 |
| Unanswerable flagged as a weak match | 1 of 2 | 0 of 8 | |

Lenient scores only count letters judged from the shipped search's own first
three, so they apply to the shipped configuration only.

**Pages and the quote (shipped).**

| Measure | Share |
| --- | --- |
| Answer page among the page links of its letter (letter in first three) | 0.49 (0.82 of the times the letter is there) |
| Quote at the top comes from the answer's letter | 0.41 |
| ... and from the answer's page | 0.21 |
| ... and contains the answer | 0.17 |

**By question style (shipped, strict).**

| Style | n | First | First eight |
| --- | --- | --- | --- |
| lay | 30 | 0.27 | 0.67 |
| fact | 20 | 0.45 | 0.75 |
| keyword | 15 | 0.47 | 0.87 |
| as_of | 13 | 0.46 | 0.92 |
| acronym | 11 | 0.55 | 1.00 |
| typo | 8 | 0.50 | 0.88 |
| scenario | 5 | 0.40 | 0.80 |

**Each ranking step, strict.** Rows add one step to the row above; the last
rows try other embedding models.

| Configuration | First | First three | First eight | MRR |
| --- | --- | --- | --- | --- |
| Vector search alone | 0.42 | 0.68 | 0.76 | 0.54 |
| + title BM25 | 0.27 | 0.52 | 0.66 | 0.40 |
| + passage BM25 | 0.29 | 0.52 | 0.69 | 0.43 |
| + normalise, pins | 0.30 | 0.56 | 0.71 | 0.45 |
| + currency and as-of | 0.45 | 0.65 | 0.78 | 0.56 |
| + program map | 0.45 | 0.65 | 0.78 | 0.56 |
| **+ graph (shipped)** | **0.41** | **0.60** | **0.80** | **0.53** |
| Shipped, + EmbeddingGemma fused | 0.45 | 0.71 | 0.89 | 0.60 |
| Shipped, all three embeddings fused | 0.48 | 0.74 | 0.87 | 0.62 |

What this says:

- **Title BM25 hurts questions not worded like titles.** Against vector search
  alone, it takes the right letter out of first place on 19 questions and
  puts it there on 4, in every style. On the original set it cost nothing.
- **Currency still pays** (+0.15 first place): replaced versions of the same
  text no longer crowd out the letter in effect.
- **More embedding models help here**, where on the original set they did
  not: fusing EmbeddingGemma lifts first-eight recall from 0.80 to 0.89.
- **Everyday wording is the weak spot**: lay questions find their letter
  first 27% of the time, and the quote answers them 7% of the time.
- **The quote is the weakest part.** It contains the answer for 17% of
  questions. For past-date questions it never came from the right letter:
  it discounts replaced letters even when the question asks about a date
  they were in effect, and it often picks a sentence from another of the
  top three letters.
- **Unanswerable questions are not recognized.** Their closest passages are
  as close as answerable questions' are; no distance threshold separates
  them (at 0.38: 5 of 8 flagged, but also 7 of 102 answerable).
- **Letters with no text take places.** DHCS's newest letters, listed but not
  yet indexed, appear in the first three for 11 of 102 questions on title
  words alone.

The per-question results are written to `eval/results/` (not tracked).
