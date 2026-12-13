# Time in the letter graph

The graph links each letter to the letters it cites and the letters it
replaced (957 nodes, 1,839 links, 159 supersessions). Search already uses it
for currency: a replaced letter is discounted, a question about a past date
keeps to the letters in force then, and a replaced letter in the results is
followed by its replacement. Spreading activation over it (personalised
PageRank from the top letters, so a letter linked to several of them rises)
measured no gain earlier and is off.

The question here: does spreading help once the graph knows about time?
Three ways of giving it time, each a search option and a setting:

| Option | Setting | What it does |
| --- | --- | --- |
| `graph_tau` | `KB_GRAPH_TAU` | A link between letters issued t years apart counts exp(−t/τ): letters of the same period lend each other more |
| `graph_slice` | `KB_GRAPH_SLICE` | Only letters in force at the question's date (today, unless it names one) may gain |
| `graph_forward` | `KB_GRAPH_FORWARD` | Activation flows from a letter only to the later letters that cite or replace it, never back |

## How much could it fix?

Before measuring, the ceiling. Of the 33 harder-set questions whose letter
is not ranked first, the letter is

| Relation to the letter ranked first | Questions |
| --- | --- |
| In the same supersession chain (a predecessor or a replacement) | 0 |
| Cited by it, or citing it | 5 |
| Linked to another of the first five | 1 |
| Not linked at all | 27 |

The currency rules already handle supersession, and 27 misses have no link
for activation to travel. At most 6 of 102 questions are within the graph's
reach, before counting any it might break.

## Results

Both question sets, against the shipped search (spreading off). "Won/lost"
counts questions whose first-ranked letter changed from wrong to right, or
right to wrong.

| Configuration | Original first | Harder first | top 3 | top 8 | MRR | Won/lost (harder) | Won/lost (original) |
| --- | --- | --- | --- | --- | --- | --- | --- |
| **Shipped** (no spreading) | **0.95** | **0.63** | **0.80** | **0.88** | **0.73** | | |
| Spreading, no time (weight 0.25) | 0.95 | 0.65 | 0.81 | 0.88 | 0.74 | 2/0 | 0/0 |
| Spreading, no time, hubs discounted | 0.93 | 0.63 | 0.80 | 0.88 | 0.73 | 3/3 | 0/1 |
| Time-weighted links, τ = 2 years | 0.95 | 0.63 | 0.81 | 0.88 | 0.73 | 1/1 | 0/0 |
| Time-weighted links, τ = 5 years | 0.95 | 0.64 | 0.81 | 0.88 | 0.73 | 1/0 | 0/0 |
| In force only | 0.95 | 0.65 | 0.81 | 0.88 | 0.74 | 2/0 | 0/0 |
| τ = 3 + in force only | 0.95 | 0.63 | 0.81 | 0.88 | 0.73 | 1/1 | 0/0 |
| Forward in time | 0.95 | 0.62 | 0.81 | 0.88 | 0.72 | 1/2 | 0/0 |
| Forward + in force only | 0.95 | 0.62 | 0.81 | 0.88 | 0.72 | 1/2 | 0/0 |
| Forward + τ = 3 + in force only | 0.95 | 0.62 | 0.81 | 0.88 | 0.72 | 1/2 | 0/0 |
| Hubs discounted + τ = 3 + in force only | 0.93 | 0.61 | 0.80 | 0.88 | 0.72 | 3/5 | 0/1 |
| τ = 3 + in force only, weight 0.5 | 0.95 | 0.62 | 0.81 | 0.88 | 0.72 | 2/3 | 0/0 |
| τ = 3 + in force only, weight 0.1 | 0.95 | 0.64 | 0.81 | 0.88 | 0.73 | 1/0 | 0/0 |

No form of time beats spreading without it, and none is a clear gain over
the shipped search:

- Spreading without time wins two questions and loses none. One (p056) is
  the only win that travels a link: its letter, APL 12-001, is cited by the
  first five and is 13 years older than the letter ranked first. Links that
  weaken with time lose exactly that question. The other (p055) any
  spreading wins, once the question's date is read correctly (below).
- Keeping gains to letters in force changes nothing: it wins and loses the
  same questions as spreading without it. (Its first version cost the
  original set's NEMT question, whose answer, APL 22-008, DHCS has replaced
  with APL 26-021, a letter not in the index yet. It now follows the
  currency rule: a letter whose replacement is not searchable still counts
  as in force.) Moving forward in time only loses two harder-set questions
  whose answer is an earlier letter (p002, p010).
- Two questions in 102 is within what chance alone would move. Spreading
  stays off; the switches remain for a larger question set.

## One fix found on the way

A question that names two dates was read by the fuller one: "in 2010, what
was due ... after the report that went to the legislature in October 2009?"
asked about October 2009, so the 2010 letter that answers it counted as not
yet issued. The first date named now frames the question. Of 155 questions
across both sets it changes only that one, and its letter rises into the top
three (harder set top 3 0.79 to 0.80, top 8 0.87 to 0.88; nothing else
moves).

## Reproduce

```
Rscript eval/graph/time_grid.R
```

Per-question results are kept in `eval/results/graph_time_grid.rds`.
