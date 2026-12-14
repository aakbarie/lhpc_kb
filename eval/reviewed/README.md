# Readers' own questions

The other question sets were written by people who knew the letters: the
original 45 in DHCS's words, the harder 102 in the words of staff roles
([eval/hard](../hard/README.md)). This one comes from the people using the
app: what they typed, and what they said about the answer.

## Where it comes from

While `KB_REVIEWS` is on (the default), the app keeps a log under
`data/reviews/`, one JSON line per event, a file per month:

| Event | What is kept |
| --- | --- |
| search | the question, with anything shaped like a member ID, phone number or email removed; how it arrived (typed, submitted, a shared link); the letters shown and their pages; the quote's letter and page; the version of search that answered |
| open | a letter and page opened from that search |
| verdict | what the reader marked, and any correction |

Under each response, a reader can mark:

| Choice | Means |
| --- | --- |
| Yes | the first letter, at the page shown, answers it |
| Right letter, wrong page | with the right page, if they know it |
| Another letter answers it | with that letter's number, and a page if they know it |
| It shows a replaced letter | with the letter in force now, if they know it |
| No letter answers this | the letters do not cover it |

While a reader is still typing, each pause's search is linked to the one it
refines ("doula", then "doula services"), so a question counts once.

Redaction removes identifiers with a shape: SSN, Medi-Cal CIN, Medicare MBI,
any run of seven or more digits, phone numbers, email addresses, and a date
after "DOB" or "born". It cannot recognise a name. The app asks readers not
to type one, and the build below prints every question for a person to read.

## Building the set

    Rscript eval/reviewed/build.R --dry-run   what it would write, and the summary
    Rscript eval/reviewed/build.R             write questions.csv
    Rscript eval/run_eval.R --set reviewed    score search on it

Verdicts become labels under three rules, all about what not to learn
(carried over from askAdoc's acceptance-testing capture):

1. **Marked wrong with nothing put in its place is not a label.** "Another
   letter answers it" or "a replaced letter" without the letter named is
   kept in the log and listed by the build, but scores nothing. A right
   letter on the wrong page still confirms the letter; only the page is
   dropped.
2. **Readers who disagree cancel out, and the build says so.** Two readers
   naming different letters means the question is ambiguous there, or more
   than one letter answers it. Picking one would hide that. A person
   decides, and can write both into `questions.csv` as the target
   ("APL 23-032; APL 24-001"). A page that one reader confirms and another
   marks wrong is dropped the same way.
3. **A correction is the most valuable record.** A miss leaves no trace in
   any log; only a reader saying so finds it. These rows are typed
   `corrected`, and `run_eval.R` reports them apart from `confirmed` ones.

One verdict counts per reader per question: their latest. Nothing is read
from silence: a search nobody marked is not counted as right. Opens are
kept as observations and never become labels, because readers open wrong
letters too.

Rows for questions the log covers are rebuilt on every run, with an id made
from the question, so a question keeps its id. Rows the log no longer covers
(its file was removed, or a conflict was resolved by hand) are kept.

The build also prints what the log shows beyond labels: questions nothing
answered well (no close passage, or a name the letters never mention),
questions marked as answered by no letter, and the letters opened most.
Those are where the letters, or search, have gaps.

## How it is meant to be used

This set is held out. Nothing in search is fitted to it, and when something
is (a memory of past questions, the page readers settle on), it must be
tested on reviewed questions it was not built from, or the score measures
memorisation. Reviewed rows carry no answer quote, and a page only when a
reader confirmed or gave one, so the quote scores are left blank (NA) for
them rather than counted as misses.

Read every question before committing `questions.csv`: it goes into a
public repository.
