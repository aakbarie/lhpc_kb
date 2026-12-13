# Assemble eval/hard/questions.csv from the sampled passages and the
# authors' questions, and check every answer against its PDF page.
#
#   Rscript eval/hard/build_questions.R
#
# Inputs: eval/hard/passages.csv (sample_passages.R) and
# eval/hard/authored.jsonl (one JSON object per passage: pid, question,
# answer_quote, usable, author). A question is kept only when its
# answer_quote is in its passage and on the cited page of the PDF.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))

P <- utils::read.csv("eval/hard/passages.csv", colClasses = "character")
A <- jsonlite::stream_in(file("eval/hard/authored.jsonl"), verbose = FALSE)
Q <- merge(A[A$usable, ], P, by = "pid")
message(nrow(A), " authored, ", sum(!A$usable), " marked unusable")

norm <- function(x) {
  x <- gsub("[‘’]", "'", gsub("[“”]", "\"", x))
  x <- gsub("-\\s+", " ", x)                 # a word broken at a line end, in the PDF or a quote
  tolower(gsub("[^A-Za-z0-9]+", " ", x))
}
in_passage <- mapply(function(a, p) grepl(trimws(norm(a)), norm(p), fixed = TRUE), Q$answer_quote, Q$passage)
idx <- apl_index()
on_page <- mapply(function(a, id, pg) {
  f <- idx$letters$filename[idx$letters$id == id][1]
  txt <- pdftools::pdf_text(file.path("data/pdf/dhcs_apl", f))[as.integer(pg)]
  grepl(trimws(norm(a)), norm(txt), fixed = TRUE)
}, Q$answer_quote, Q$letter, Q$page)
names_letter <- grepl("\\b(APL|PL)\\s*\\d{2}-\\d{3}\\b", Q$question)
bad <- !in_passage | !on_page | names_letter
if (any(bad)) {
  message("dropped ", sum(bad), ":")
  print(data.frame(pid = Q$pid[bad], in_passage = in_passage[bad], on_page = on_page[bad], names_letter = names_letter[bad]), row.names = FALSE)
}
Q <- Q[!bad, ]

out <- data.frame(id = Q$pid, input = Q$question, target = Q$letter, type = Q$style, as_of = Q$as_of,
                  page = Q$page, answer_quote = Q$answer_quote, author = Q$author)

# Questions no letter answers: the key terms have no match in the corpus
# (checked when the set was built). Two are close to Medi-Cal on purpose.
none <- data.frame(
  id = sprintf("u%02d", 1:8),
  input = c("What is the Medicare Part D late enrollment penalty?",
            "Texas STAR+PLUS service coordination requirements",
            "OSHA bloodborne pathogen training for clinic staff",
            "employer shared responsibility penalty under the ACA",
            "TRICARE referral rules for military families",
            "Does Medi-Cal cover dental implants?",
            "COBRA continuation coverage after leaving a job",
            "Do clinic employees get paid for jury duty?"),
  target = "NOT_IN_LETTERS", type = c("none_near", "none", "none", "none", "none", "none_near", "none", "none"),
  as_of = "", page = "", answer_quote = "", author = "set builder")
out <- rbind(out[order(out$id), ], none)
utils::write.csv(out, "eval/hard/questions.csv", row.names = FALSE)
message("wrote eval/hard/questions.csv: ", sum(out$target != "NOT_IN_LETTERS"), " answerable, ",
        sum(out$target == "NOT_IN_LETTERS"), " unanswerable")

# How much of each question's wording is its letter's title? A measure of
# how far the questions are from DHCS's own words, for both sets.
stop_w <- c("the", "and", "for", "of", "to", "in", "a", "an", "on", "is", "are", "what", "which", "does", "do",
            "plan", "plans", "all", "letter", "apl", "medi", "cal", "managed", "care", "health", "with", "by", "or")
cw <- function(x) setdiff(unique(tolower(unlist(strsplit(x, "[^A-Za-z0-9]+")))), c("", stop_w))
overlap <- function(q, t) { qw <- cw(q); if (!length(qw)) 0 else mean(qw %in% stem_terms(cw(t)) | stem_terms(qw) %in% stem_terms(cw(t))) }
title_of <- function(id) clean_title(idx$letters$raw_title[match(id, idx$letters$id)])
old <- utils::read.csv("eval/questions.csv", colClasses = "character")
old <- old[old$target != "NOT_IN_LETTERS", ]
o1 <- mapply(function(q, t) overlap(q, title_of(trimws(strsplit(t, ";")[[1]][1]))), old$input, old$target)
h <- out[out$target != "NOT_IN_LETTERS", ]
o2 <- mapply(function(q, t) overlap(q, title_of(t)), h$input, h$target)
cat(sprintf("Share of a question's words found in its letter's title: original set %.2f, harder set %.2f\n",
            mean(o1), mean(o2)))
print(round(tapply(o2, h$type, mean), 2))
