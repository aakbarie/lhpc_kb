# Score document expansion (eval/expansion/generate.R) on both question sets.
#
#   Rscript eval/expansion/score.R [--words] [--source FILE] [--only CSV]
#
# --words   scores search by words alone only, leaving Ollama to the generator
# --source  the generated questions, a JSON-lines file with chunk_id and
#           questions (default data/experiments/expansion.jsonl, the local model)
# --only    keep questions only for the passages a CSV's chunk_id column lists
#           (data/experiments/pilot_chunks.csv), so writers are compared on
#           the same passages
#
# Builds data/experiments/expansion.duckdb with three full-text indexes over
# the same passages, tokenised as the index's own (lower case, letters only,
# English stopwords, Porter stems):
#
#   text       the passage alone: must reproduce today's word-only numbers
#   expanded   the passage and its generated questions (classic doc2query)
#   questions  the generated questions alone, as a lane of their own
#
# and a translation table, readers' words to the letters' words, learned
# from the generated questions beside their passages: when "phone" keeps
# appearing in questions about passages that say "audio-only" and
# "telehealth", a question saying "phone" also looks for those. It applies
# to wordings no generated question used, at the cost of a table lookup.
# It is learned from the local model's questions and the letters only,
# never from the question sets it is scored on.
#
# and runs search with each in place of the passage BM25 lane, with and
# without the two embedding models. A partial expansion file can be scored:
# its passages are a seeded random sample of all of them.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
options(width = 200)

idx <- apl_index()
cfg <- idx$cfg
argv <- commandArgs(TRUE)
arg <- function(name, default) if (name %in% argv) argv[match(name, argv) + 1] else default
src <- arg("--source", file.path(dirname(cfg$store_path), "experiments", "expansion.jsonl"))
exp <- lapply(readLines(src, warn = FALSE), function(x) tryCatch(jsonlite::fromJSON(x), error = function(e) NULL))
exp <- exp[!vapply(exp, function(e) is.null(e) || !length(e$questions), NA)]
qtext <- stats::setNames(vapply(exp, function(e) paste(e$questions, collapse = "\n"), ""),
                         vapply(exp, function(e) as.character(e$chunk_id), ""))
qtext <- qtext[!duplicated(names(qtext))]
only <- arg("--only", NA)
if (!is.na(only)) qtext <- qtext[names(qtext) %in% as.character(utils::read.csv(only)$chunk_id)]
cat(sprintf("Questions from %s%s\n", src, if (is.na(only)) "" else paste0(", only passages in ", only)))

ch <- dbGetQuery(idx$con, sprintf("SELECT e.chunk_id, d.text[e.start:e.end] AS text FROM embeddings e JOIN documents d USING (doc_id)
                                    WHERE e.plan_id = '%s'", SEARCH_SOURCE))
cat(sprintf("%d of %d passages have generated questions (%.0f%%)\n", length(qtext), nrow(ch), 100 * length(qtext) / nrow(ch)))
q <- qtext[as.character(ch$chunk_id)]
tabs <- list(
  text = data.frame(chunk_id = ch$chunk_id, text = ch$text),
  expanded = data.frame(chunk_id = ch$chunk_id, text = ifelse(is.na(q), ch$text, paste(ch$text, q, sep = "\n"))),
  questions = data.frame(chunk_id = as.integer(names(qtext)), text = unname(qtext)))

db <- file.path(dirname(cfg$store_path), "experiments", "expansion.duckdb")
try(dbExecute(idx$con, "DETACH x_exp"), silent = TRUE)
unlink(c(db, paste0(db, ".wal")))
wc <- dbConnect(duckdb(), db)
invisible(dbExecute(wc, "LOAD fts"))
for (n in names(tabs)) {
  dbWriteTable(wc, n, tabs[[n]])
  invisible(dbExecute(wc, sprintf("PRAGMA create_fts_index('%s', 'chunk_id', 'text', stemmer = 'porter', stopwords = 'english',
                         ignore = '(\\.|[^a-z])+', strip_accents = 1, lower = 1, overwrite = 1)", n)))
}

# The translation table. For a readers' word u (commoner in the questions
# than in the letters) and a letter word v: P(v | u), the share of passages
# whose questions say u that themselves say v, kept when it is at least
# three times v's share of all passages, from at least three passages; the
# five best v for each u.
invisible(dbExecute(wc, "
CREATE TABLE translate AS
WITH q AS (SELECT DISTINCT doc.name AS chunk_id, d.term FROM fts_main_questions.terms t
             JOIN fts_main_questions.docs doc ON doc.docid = t.docid JOIN fts_main_questions.dict d ON d.termid = t.termid),
     p_all AS (SELECT DISTINCT doc.name AS chunk_id, d.term FROM fts_main_text.terms t
             JOIN fts_main_text.docs doc ON doc.docid = t.docid JOIN fts_main_text.dict d ON d.termid = t.termid),
     n AS (SELECT (SELECT count(DISTINCT chunk_id) FROM q)::DOUBLE AS nq, (SELECT count(*) FROM fts_main_text.docs)::DOUBLE AS np),
     qf AS (SELECT term, count(*)::DOUBLE AS nu FROM q GROUP BY 1),
     pf AS (SELECT term, count(*)::DOUBLE AS df FROM p_all GROUP BY 1),
     pair AS (SELECT q.term AS u, p.term AS v, count(*)::DOUBLE AS nuv
                FROM q JOIN p_all p USING (chunk_id) WHERE q.term <> p.term GROUP BY 1, 2 HAVING count(*) >= 3),
     cand AS (SELECT pair.u, pair.v, pair.nuv / qf.nu AS p_vu, (pair.nuv / qf.nu) / (pf.df / n.np) AS lift
                FROM pair JOIN qf ON qf.term = pair.u JOIN pf ON pf.term = pair.v CROSS JOIN n
                LEFT JOIN pf pu ON pu.term = pair.u
               WHERE qf.nu / n.nq > coalesce(pu.df, 0) / n.np)
SELECT u, v, p_vu, lift FROM cand WHERE lift >= 3
QUALIFY row_number() OVER (PARTITION BY u ORDER BY p_vu * ln(lift) DESC) <= 5"))
tr_n <- dbGetQuery(wc, "SELECT count(DISTINCT u) AS u, count(*) AS pairs FROM translate")
cat(sprintf("translation table: %d readers' words, %d pairs\n", tr_n$u, tr_n$pairs))
dbDisconnect(wc, shutdown = TRUE)
invisible(dbExecute(idx$con, sprintf("ATTACH '%s' AS x_exp (READ_ONLY)", db)))

# The search's own BM25, pointed at one of these indexes.
lane_sql <- function(n) {
  s <- gsub("fts_main_chunks.", sprintf("x_exp.fts_main_%s.", n), BM25_SQL, fixed = TRUE)
  # The stopword list is the same English one; keep reading it from the index.
  gsub(sprintf("x_exp.fts_main_%s.stopwords", n), "fts_main_chunks.stopwords", s, fixed = TRUE)
}
bm25_on <- function(n, text, top_k = 80) {
  r <- tryCatch(dbGetQuery(idx$con, sprintf(lane_sql(n), as.integer(top_k), SEARCH_SOURCE), params = list(text)),
                error = function(e) { message(conditionMessage(e)); NULL })
  if (is.null(r) || !nrow(r)) NULL else { r$rank <- seq_len(nrow(r)); r }
}
# Two word lanes fused as the search fuses lanes (RRF, k = 10), returned as
# passage rows in the fused letter order, each letter led by its best passage.
bm25_fused <- function(text, top_k = 80) {
  a <- bm25_on("text", text, top_k); b <- bm25_on("questions", text, top_k)
  if (is.null(a) && is.null(b)) return(NULL)
  s <- add_scores(add_scores(stats::setNames(numeric(), character()), rrf(unique(a$id), 10), 1), rrf(unique(b$id), 10), 1)
  ids <- names(sort(s, decreasing = TRUE))
  r <- rbind(a, b)
  r <- r[order(match(r$id, ids), -r$s), , drop = FALSE]
  r <- r[!duplicated(r$chunk_id), , drop = FALSE]
  r$rank <- seq_len(nrow(r))
  r
}

# A question's stems, tokenised as the indexes are.
stems <- function(text) dbGetQuery(idx$con, "SELECT DISTINCT stem(w, 'porter') AS term
  FROM (SELECT unnest(string_split_regex(trim(regexp_replace(lower(strip_accents(?)), '[^a-z]+', ' ', 'g')), ' ')) AS w)
 WHERE w <> '' AND w NOT IN (SELECT sw FROM fts_main_chunks.stopwords)", params = list(text))$term
# The question's own words at weight 1, and the letter words its readers'
# words translate to at alpha times P(v | u). alpha is set, not tuned.
translated <- function(text, alpha = 0.3) {
  q <- stems(text)
  if (!length(q)) return(list(terms = q, wt = numeric()))
  t <- dbGetQuery(idx$con, sprintf("SELECT u, v, p_vu FROM x_exp.translate WHERE u IN (%s)", paste0("'", q, "'", collapse = ",")))
  t <- t[!t$v %in% q, , drop = FALSE]
  w <- if (nrow(t)) tapply(t$p_vu, t$v, max) else numeric()
  list(terms = c(q, names(w)), wt = c(rep(1, length(q)), alpha * as.numeric(w)))
}
# BM25 with a weight per term, on one of the experiment's indexes.
bm25_weighted <- function(n, tq, top_k = 80) {
  if (!length(tq$terms)) return(NULL)
  vals <- paste(sprintf("('%s', %.6f)", tq$terms, tq$wt), collapse = ",")
  r <- dbGetQuery(idx$con, sprintf("
WITH qw AS (SELECT * FROM (VALUES %s) v(term, wt)),
qt AS (SELECT d.termid, d.df, qw.wt FROM x_exp.fts_main_%s.dict d JOIN qw ON d.term = qw.term),
tf AS (SELECT t.docid, t.termid, count(*) AS tf FROM x_exp.fts_main_%s.terms t JOIN qt USING (termid) GROUP BY 1, 2),
st AS (SELECT num_docs, avgdl FROM x_exp.fts_main_%s.stats),
sc AS (SELECT doc.name AS chunk_id, sum(qt.wt * ln((st.num_docs - qt.df + 0.5) / (qt.df + 0.5) + 1) * tf.tf * 2.2 /
          (tf.tf + 1.2 * (1 - 0.75 + 0.75 * doc.len / st.avgdl))) AS s
         FROM tf JOIN qt USING (termid) JOIN x_exp.fts_main_%s.docs doc ON doc.docid = tf.docid CROSS JOIN st
        GROUP BY 1 ORDER BY s DESC LIMIT %d)
SELECT e.doc_id, e.chunk_id, e.policy_number AS id, e.page, sc.s FROM sc JOIN embeddings e ON e.chunk_id = sc.chunk_id
 WHERE e.plan_id = '%s' ORDER BY sc.s DESC", vals, n, n, n, n, as.integer(top_k), SEARCH_SOURCE))
  if (!nrow(r)) NULL else { r$rank <- seq_len(nrow(r)); r }
}

load_set <- function(set) {
  q <- utils::read.csv(if (set == "default") "eval/questions.csv" else file.path("eval", set, "questions.csv"), colClasses = "character")
  q$targets <- lapply(q$target, function(t) trimws(strsplit(t, ";")[[1]]))
  q
}
SETS <- list(default = load_set("default"), hard = load_set("hard"))
score <- function(ids, tg) { r <- match(tg, ids)
  c(hit1 = as.numeric(length(ids) > 0 && ids[1] %in% tg), r3 = mean(!is.na(r) & r <= 3), r8 = mean(!is.na(r) & r <= 8),
    mrr = if (all(is.na(r))) 0 else 1 / min(r, na.rm = TRUE)) }
orig <- bm25_lane
run <- function(name, opts, lane = NULL) {
  if (!is.null(lane)) bm25_lane <<- function(idx, text, top_k = 80) lane(text, top_k)
  on.exit(bm25_lane <<- orig)
  do.call(rbind, lapply(names(SETS), function(sn) {
    s <- SETS[[sn]]; a <- s$target != "NOT_IN_LETTERS"
    m <- t(vapply(seq_len(nrow(s)), function(i) {
      r <- search_letters(s$input[i], idx, opts = opts)
      c(if (a[i]) score(r$letters$id %||% character(), s$targets[[i]]) else c(hit1 = NA, r3 = NA, r8 = NA, mrr = NA),
        ms = r$trace$total_ms %||% NA)
    }, numeric(5)))
    lay <- a & s$type == "lay"
    data.frame(set = sn, config = name, n = sum(a), first = mean(m[a, "hit1"]), top3 = mean(m[a, "r3"]), top8 = mean(m[a, "r8"]),
               mrr = mean(m[a, "mrr"]), lay_first = if (any(lay)) mean(m[lay, "hit1"]) else NA, ms = stats::median(m[, "ms"]))
  }))
}

words <- search_opts(vector_lanes = character(), excerpt = FALSE)
both <- search_opts(excerpt = FALSE)
res <- rbind(
  run("words: today's index", words),
  run("words: passage text (rebuilt)", words, function(t, k) bm25_on("text", t, k)),
  run("words: passage + questions", words, function(t, k) bm25_on("expanded", t, k)),
  run("words: passage, questions as a lane", words, bm25_fused),
  run("words: passage, question translated", words, function(t, k) bm25_weighted("text", translated(t), k)),
  run("words: passage + questions, translated", words, function(t, k) bm25_weighted("expanded", translated(t), k)),
  if (!"--words" %in% argv) rbind(
    run("shipped: two models + words", both),
    run("shipped, words with questions", both, function(t, k) bm25_on("expanded", t, k)),
    run("shipped, questions as a lane", both, bm25_fused),
    run("shipped, words with questions, translated", both, function(t, k) bm25_weighted("expanded", translated(t), k))))
num <- c("first", "top3", "top8", "mrr", "lay_first")
res[num] <- lapply(res[num], round, 2); res$ms <- round(res$ms)
print(res, row.names = FALSE)
tag <- sub("\\.jsonl$", "", basename(src))
f <- file.path("eval", "results", format(Sys.time(), paste0("expansion-", tag, if (!is.na(only)) "-pilot", "-%Y%m%d-%H%M.csv")))
dir.create(dirname(f), showWarnings = FALSE)
utils::write.csv(res, f, row.names = FALSE)
cat("\n", f, "\n")
