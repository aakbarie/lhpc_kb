# Acceptance testing, December 13, 2026

Seven testers, each in one role, used APL Search through a real browser
(headless Chrome) and took screenshots of what they saw. Each claimed failure
was checked against its screenshot or against the source letters before it
was fixed. Then the fixes were retested the same way.

**Result.** Before the fixes, five of the seven roles would not accept the
build. The causes were letters called current when DHCS had retired them,
quotes taken from the wrong letter or cited at the wrong page, a written
answer that froze everyone else's search, and a reader's blank key that fell
back to the operator's. All of those are fixed, and 184 automated tests now
cover them (135 before). What remains open is listed at the end. Most of it
is ranking quality on everyday wording, and hardening that belongs to a
hosted deployment.

## Roles and verdicts

| Role | What they tested | Verdict before | After the fixes |
| --- | --- | --- | --- |
| Clinic front-office staff | Everyday questions, the quote, the viewer, the written answer | Not ready: wrong-letter quotes, retired letters called current, a wrong written answer | Quotes and statuses fixed; ranking on some everyday wording still open |
| Plan compliance analyst | Every status and date against DHCS's record; every quote against its PDF page | Not accepted: retired letters current, wrong dated answers, 5 of 34 quotes off by a page | All 369 badges were already right; the rest fixed; quotes 20 of 20 on their page |
| Call-centre representative | Speed, keyboard, rapid typing, several users at once | Ready for one user; not for a shared server: one written answer froze every other session for 22 to 30 s | Answers run in the background; a second user's searches took 105 to 425 ms while one was written |
| Written-answer user | Server model, own provider and key, citations | Passed with issues: key carried across providers, status cited to a page | Fixed |
| Administrator | Fresh install, missing pieces, misconfiguration, readiness | Passed with issues: no graph meant every letter was called current; stale readiness | Fixed |
| Accessibility and mobile reviewer | WCAG 2.2 AA, phone, tablet, 200% zoom | Failed: 9 AA failures | AA failures fixed; three low items open |
| Security tester | XSS, injection, paths, keys, malformed input | Fine locally, not ready to host: an operator-key fallback (high), any-URL Azure endpoint (medium) | Both fixed; hosting hardening is for the proxy |

## Before and after

**A letter DHCS retired.** Before, the app called APL 18-013 current, because
nothing had superseded it. DHCS marks such letters "RETIRED" in the title. The
app now reads that, demotes retired letters in ranking, and badges them.

| Before | After |
| --- | --- |
| ![Retired letter called current](images/before-retired.png) | ![Retired letter said to be retired](images/after-retired.png) |

**The quote at the top.** Before, the quote came from the top letter only,
here a superseded one, though a better answer (APL 25-006, interpreters 24
hours a day) was fourth. The quote is now the best sentence on the top three
letters' pages. A letter no longer in effect competes at a discount, and a
quote from one says so. The quote is also cited at the page it is on: a
passage that crosses a page break is cut at DHCS's running header.

| Before | After |
| --- | --- |
| ![Quote from a superseded letter](images/before-quote.png) | ![Quote from the letter in effect](images/after-quote.png) |

**An installation without the letter graph.** Before, every letter was
"current", the statement said so, and the viewer showed "404 Not Found" for a
missing PDF. Now the app says it cannot tell and shows no status, and the
viewer links to the letter on the DHCS site.

| Before | After |
| --- | --- |
| ![No graph: false current claims](images/before-no-graph.png) | ![No graph: no claim](images/after-no-graph.png) |

**On a phone.** Before, the page scrolled sideways (a long URL in a passage),
the letter opened above the results out of view, and its header overlapped.
Phones now open a letter in their own PDF viewer, long text wraps, and page
links are 24 px targets.

| Before | After |
| --- | --- |
| ![Phone viewer header overlapping](images/before-phone.png) | ![Phone results fitting the screen](images/after-phone.png) |

## Findings and their status

Severity is the tester's. "Verified" means the claim was checked against the
screenshot or the letter before fixing.

### Status and dates

| Finding | Role | Severity | Status |
| --- | --- | --- | --- |
| Letters DHCS titles "RETIRED" (12 indexed) shown as Current, and "is current" in statements | provider, compliance, call-centre | major | Fixed: status `retired`, demoted, badged, stated |
| With no graph, every letter called current | administrator | high | Fixed: status `unknown`, no badge, "cannot say" |
| "Was APL 23-032 in effect in 2020?" answered "still in force" | compliance | major | Fixed: "was not in effect in 2020: it was issued December 22, 2023" |
| "Was APL 17-014 in effect in 2018?" opened with "no longer in effect" | compliance | minor | Fixed: answered for 2018 |
| One date given for two replacements | compliance | major | Fixed: each replacement with its own date |
| APL 17-019 shown as "current version of APL 02-003" | provider | minor | Fixed: DHCS's list confused PL 02-003 with APL 02-003; the graph now drops a supersession when the newer letter's title names the PL |
| A letter DHCS lists but the index lacks got no statement | compliance | minor | Fixed |
| "APL 05-005, (issued NA)" | compliance | minor | Fixed |
| A bare letter number ("23-032") got no status; "23032", "APL 22-6" and "2023-032" found nothing | provider, call-centre | minor | Fixed |

### The quote, pages and ranking

| Finding | Role | Severity | Status |
| --- | --- | --- | --- |
| Quote from a retired, superseded or off-topic letter while the answer sat lower | provider | major | Fixed as above |
| Quote cited a page it is not on (5 of 34), when the passage crossed a page break | compliance | major | Fixed: 20 of 20 checked against the PDFs |
| Quote joined two sentences that are not adjacent in the letter | found in retest | major | Fixed |
| Stray footnote number at the start of a quote; a list fragment quoted | provider | minor | Fixed |
| 1999 and 2000 letters ranked first ("prior auth for urgent care") | provider, compliance | major | Fixed: recency weight 0.1 to 0.3; the 45-question evaluation is unchanged |
| Statement titles garbled by DHCS's nested notes and attachment lists | call-centre | cosmetic | Fixed |
| A result snippet runs onto the next page (13 of 81) | compliance | minor | Open |

### Written answers and keys

| Finding | Role | Severity | Status |
| --- | --- | --- | --- |
| One written answer froze every other session for 22 to 30 s | call-centre | blocker | Fixed: answers run in background R processes (mirai); a late answer for an earlier search is dropped |
| A reader's own provider with a blank key used the operator's key | security, answers | high | Fixed, with a test |
| A reader's Azure endpoint could be any address, called by the server | security | medium | Fixed: https on an Azure OpenAI host only (`KB_AZURE_HOSTS` adds others) |
| A key typed for one provider carried over to the next | answers | medium | Fixed: cleared when the provider changes |
| The key stayed in the browser's input cache after Save | security, answers | info | Fixed |
| Choosing Off kept the reader's key | security | info | Fixed: leaving "own" forgets it |
| A status was cited to a page that does not mention it | compliance, answers | major | Fixed: status goes to the model as catalog facts, cited "(DHCS catalog)" |
| An embedding model was accepted as a writer | answers | minor | Fixed |
| Operator wording ("KB_CHAT_MODEL") shown to readers | answers | minor | Fixed |

### Running it

| Finding | Role | Severity | Status |
| --- | --- | --- | --- |
| A `.env` inline comment became the value | administrator | medium | Fixed |
| An empty `KB_CHAT_MODEL` with a hosted provider meant gpt-4 | administrator | medium | Fixed: empty means off |
| Readiness checked once per process; Re-check per session | administrator | medium | Fixed: shared, re-checked each minute |
| Ollama stopping after start-up gave keyword-only results silently | administrator | medium | Fixed: a notice above the results |
| A hung embedder cost every search 15 s | administrator | medium | Fixed: 8 s timeout, then a minute's rest |
| A misconfigured server model showed as "optional" | administrator | medium | Fixed: "missing" in Status; readers see no banner, since search is unaffected |
| Readiness ignored `LHPC_DATA_DIR`; a corrupt graph was "not found" | administrator | low | Fixed |
| A port in use printed "Listening on" before failing | administrator | low | Fixed: checked before loading |
| Guide labels, Appendix A gaps, README missing `install.R --all` | administrator | low | Fixed |

### Input and security

| Finding | Role | Severity | Status |
| --- | --- | --- | --- |
| Invalid UTF-8, a NUL byte, a doubled `?q=` or a tampered message ended the session or showed an R error | security | low | Fixed: one clean string; letter and page checked; errors sanitized |
| The highlighter re-marked its own tags ("marked") and split entities ("amp") | security | low | Fixed: one pass |
| No XSS, SQL injection, path traversal or key leak found | security | | Passed |
| A websocket from another site's page is accepted | security | low | The app closes such a session at once; rejecting the handshake is for the proxy |
| No CSP, frame or referrer headers; a NUL in a static path picks the content type | security | low | Open, for the reverse proxy when hosted |

### Accessibility and keyboard

| Finding | Role | Severity | Status |
| --- | --- | --- | --- |
| No `lang`; dialogs unnamed; focus lost after dialogs and the viewer | accessibility | AA failures | Fixed |
| Results page wider than a phone; viewer header overlapping | accessibility | AA failures | Fixed |
| Page-number links under 24 px | accessibility | AA failure | Fixed |
| Focus rings under 3:1 | accessibility | AA failure | Fixed: solid 2 px, 6.8:1 |
| The whole response was a live region | accessibility | medium | Fixed: a short count is announced |
| No main landmark, skip link or Search button | accessibility | low to medium | Fixed |
| The letter opened out of view below 992 px | accessibility, provider | high | Fixed: phones use their own viewer; tablets scroll to it and focus it |
| Escape in the search box wiped the question | call-centre | major | Fixed |
| A new search left the last letter open | call-centre | minor | Fixed |
| Back left the app | provider, call-centre | minor | Fixed: each search is a history entry |
| "the", "!!!" listed unrelated letters | call-centre | minor | Fixed: asks for more words |
| Space did not open Status | call-centre | minor | Fixed |
| Escape does nothing while focus is inside the PDF | accessibility | medium | Open: the browser's PDF viewer owns its keys |
| Highlight and chip borders below 3:1; no dark theme | accessibility | low | Open |

## Still open

- **Ranking on everyday wording.** "Can a member keep seeing their old
  doctor" does not reach APL 23-022, though "continuity of care" puts it
  first. "MEDS 834 file" does not lead with the newest schedule.
  "Continuity of care rules in 2016" names the wrong best match, though the
  right letter is second and supplies the quote. The 45-question evaluation
  does not contain questions like these. A harder set, written as staff ask,
  is the next measure to build.
- **Written answers from a small local model.** On the urgent-appointment
  question, the local model (apl-gemma4) answered a different question and
  said "urban youth" where the letter says foster youth. Its citations now
  check out, and the footer tells the reader to check the letters. A
  stronger model, the reader's own or the server's, is the remedy.

  ![The written answer that answered a different question](images/open-written-answer.png)

- **Hosting.** Security headers, rejecting websockets from other origins at
  the handshake, and refusing NUL bytes in paths belong in the reverse proxy
  that will sit in front of a hosted instance.
- **Not tested.** Real phones and their PDF viewers, real screen readers,
  and a hosted deployment.

## A lesson about the test itself

The testers shared one running instance, and fixes were being written in the
same working tree. Shiny re-reads `app.R` for each new session and serves
`app.js` fresh, so a fix made mid-test reached the shared instance. One of
those fixes had a bug: a message handler with no argument, which Shiny
rejects. From about 12:03 to 12:11 it stopped new sessions from rendering.
That was the outage the compliance analyst reported, not a fault in the
tested build. The next round should run against its own instance, started
from a fixed commit.

## Re-running

The scripts live outside the repository (they drive a browser against a
running instance). The pieces that matter are in the repository:

- `Rscript tests/run.R`: 184 tests, including one for each fix above that
  can be tested without a browser.
- `Rscript eval/run_eval.R --quick`: the ranking measure.
- `Rscript docs/tools/capture_screenshots.R`: the guide's figures, which
  exercise the main screens end to end.
