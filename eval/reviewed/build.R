# Turn what readers recorded into a question set search is scored on.
#
#   Rscript eval/reviewed/build.R             write eval/reviewed/questions.csv, print the summary
#   Rscript eval/reviewed/build.R --dry-run   print only
#   Rscript eval/reviewed/build.R --min 2     a question needs two readers' verdicts
#
# Reads the log the app keeps (KB_REVIEW_DIR, default data/reviews), folds
# readers' verdicts into one answer per question under the rules in
# R/reviews.R, and writes them in the format of eval/hard/questions.csv, so
#
#   Rscript eval/run_eval.R --set reviewed
#
# scores search on them. Rows for questions the log covers are rebuilt from
# it on every run; other rows (from logs since removed, or a conflict
# resolved by hand, say "APL 23-032; APL 24-001") are kept.
#
# READ THE QUESTIONS BEFORE COMMITTING THE FILE. The log removes anything
# shaped like a member ID, phone number or email, but cannot recognise a
# name. Every question this run would write is printed below for that reason.

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d) d <- dirname(d)
  setwd(d)
})
suppressMessages(source("R/reviews.R"))

argv <- commandArgs(TRUE)
dry <- "--dry-run" %in% argv
min_reviews <- if ("--min" %in% argv) as.integer(argv[match("--min", argv) + 1]) else 1L

cfg <- kb_config()
recs <- read_reviews(cfg)
cat(sprintf("Log: %s (%d events)\n", cfg$review_dir, length(recs)))
if (!length(recs)) {
  cat("Nothing recorded yet. The app writes here while KB_REVIEWS is on (the default).\n")
  quit(save = "no")
}

s <- review_summary(recs)
cat(sprintf("\n%d searches, %d distinct questions, %d readers; %d had something removed; %d verdicts\n",
            s$searches, s$questions, s$sessions, s$redacted, s$verdicts))
if (s$verdicts) { cat("\nVerdicts\n"); print(s$by_verdict) }
if (nrow(s$weak)) {
  cat("\nAsked, and nothing answered well (no close passage, or names something the letters never mention)\n")
  print(s$weak, row.names = FALSE)
}
if (nrow(s$no_letter)) { cat("\nMarked as answered by no letter\n"); print(s$no_letter, row.names = FALSE) }
if (length(s$opened)) { cat("\nLetters opened most\n"); print(s$opened) }

folded <- fold_reviews(recs, min_reviews = min_reviews)
ex <- attr(folded, "excluded"); cf <- attr(folded, "conflicts")
if (nrow(ex)) { cat("\nNot used as answers (rule 1: nothing put in place of what was marked wrong)\n"); print(ex, row.names = FALSE) }
if (nrow(cf)) {
  cat("\nReaders disagreed (rule 2: letters dropped, or the page dropped). Resolve by hand in questions.csv if one is right, or both.\n")
  print(cf, row.names = FALSE)
}

new <- reviewed_questions(folded)
out <- "eval/reviewed/questions.csv"
old <- if (file.exists(out)) utils::read.csv(out, colClasses = "character") else new[0, ]
kept <- old[!old$id %in% new$id, , drop = FALSE]
all <- rbind(new, kept)
all <- all[order(all$id), , drop = FALSE]

cat(sprintf("\n%d questions from verdicts (%d confirmed, %d corrected, %d answered by no letter), %d kept from before\n",
            nrow(new), sum(new$type == "confirmed"), sum(new$type == "corrected"), sum(new$type == "not_in_letters"),
            nrow(kept)))
if (nrow(new)) {
  cat("\nEvery question this writes. Read them for names or other details about a person before committing:\n")
  for (i in seq_len(nrow(new))) cat(sprintf("  %s  %-14s %s\n", new$id[i], new$target[i], new$input[i]))
}
if (dry) {
  cat("\n--dry-run: nothing written.\n")
} else {
  utils::write.csv(all, out, row.names = FALSE)
  cat(sprintf("\nWrote %s (%d questions). Score search on it: Rscript eval/run_eval.R --set reviewed\n", out, nrow(all)))
}
