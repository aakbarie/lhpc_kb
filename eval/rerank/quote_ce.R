# The cross-encoder as the quote's sentence picker, on quote_lab.R's candidates.
#   Rscript eval/rerank/quote_ce.R   (after quote_lab.R and score_ce.py on sent-hard.csv, sentctx-hard.csv)
suppressMessages(source("R/search.R"))
S <- readRDS("eval/results/rerank/sentences.rds")
ce <- utils::read.csv("eval/results/rerank/ce-sent-hard.csv", colClasses = c(qid = "character"))
cc <- utils::read.csv("eval/results/rerank/ce-sentctx-hard.csv", colClasses = c(qid = "character"))
cos <- function(m, v) as.numeric(m %*% v) / (sqrt(rowSums(m^2)) * sqrt(sum(v^2)))
lex <- function(q, s) { t <- unique(stem_terms(content_terms(q))); vapply(s, function(x) if (!length(t)) 0 else mean(t %in% stem_terms(content_terms(x))), 0) }
z <- function(x) if (stats::sd(x) > 0) (x - mean(x)) / stats::sd(x) else x * 0
n <- 102
variants <- list(
  "shipped (nomic + lexical)" = function(x, a, b) cos(x$sv_nomic, x$qv_nomic) + 0.3 * lex(x$question, x$sents$sentence),
  "cross-encoder, sentence" = function(x, a, b) a,
  "cross-encoder, with neighbours" = function(x, a, b) b,
  "cross-encoder, both" = function(x, a, b) z(a) + z(b),
  "shipped + cross-encoder (z)" = function(x, a, b) z(cos(x$sv_nomic, x$qv_nomic) + 0.3 * lex(x$question, x$sents$sentence)) + z(a),
  "shipped + cross-encoder both (z)" = function(x, a, b) z(cos(x$sv_nomic, x$qv_nomic) + 0.3 * lex(x$question, x$sents$sentence)) + z(a) + z(b))
rows <- lapply(names(variants), function(v) {
  r <- vapply(S, function(x) {
    a <- ce$score[ce$qid == x$id][order(ce$doc_id[ce$qid == x$id])]
    b <- cc$score[cc$qid == x$id][order(cc$doc_id[cc$qid == x$id])]
    s <- variants[[v]](x, a, b)
    s1 <- s * ifelse(x$sents$letter_rank == 1, 1, 0.9)
    c(x$sents$answers[which.max(s)], x$sents$answers_ctx[which.max(s)], x$sents$answers[which.max(s1)])
  }, logical(3))
  data.frame(scorer = v, `holds answer` = round(sum(r[1, ]) / n, 2), `with neighbours` = round(sum(r[2, ]) / n, 2),
             `top letter preferred` = round(sum(r[3, ]) / n, 2), check.names = FALSE)
})
print(do.call(rbind, rows), row.names = FALSE)
