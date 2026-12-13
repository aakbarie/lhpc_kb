# Turn the relevance judges' verdicts into eval/hard/judgments.csv.
#
#   Rscript eval/hard/build_judgments.R <pool.csv> <verdicts.jsonl>
#
# The pool holds, for each question, every letter other than its target
# that the shipped search put in its first three, with the page it showed.
# Judges saw only the question and that page's text; they did not know
# which letter was the target or what rank it had, and judged content only
# ("yes", "partly", "no"). Here a "yes" becomes an accepted answer if the
# letter was also in effect when the question asks about: on its as_of
# date, or now when it gives none.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/search.R"))
a <- commandArgs(TRUE)
pool <- utils::read.csv(a[1], colClasses = "character")
v <- jsonlite::stream_in(file(a[2]), verbose = FALSE)
J <- merge(pool[, c("jid", "id", "letter", "rank", "page")], v[, c("jid", "verdict", "reason")], by = "jid")
qs <- utils::read.csv("eval/hard/questions.csv", colClasses = "character")
L <- apl_index()$letters

in_effect <- mapply(function(id, letter) {
  r <- L[L$id == letter, ][1, ]; as_of <- qs$as_of[qs$id == id]
  if (is.na(r$id) || !isTRUE(r$in_index)) return(FALSE)
  if (nzchar(as_of)) {
    nzchar(r$issued) && r$issued <= as_of && (is.na(r$until) || as_of < r$until) && r$status != "retired"
  } else r$status == "current"
}, J$id, J$letter)

J$content <- J$verdict
J$in_effect <- in_effect
J$verdict <- ifelse(J$content == "yes" & in_effect, "answers",
             ifelse(J$content == "yes", "answers_not_in_effect", J$content))
J <- J[order(J$id, as.integer(J$rank)), c("id", "letter", "rank", "page", "content", "in_effect", "verdict", "reason")]
utils::write.csv(J, "eval/hard/judgments.csv", row.names = FALSE)
message("wrote eval/hard/judgments.csv: ", nrow(J), " judgments")
print(table(J$verdict))
cat("questions gaining a second accepted letter:", length(unique(J$id[J$verdict == "answers"])), "\n")
