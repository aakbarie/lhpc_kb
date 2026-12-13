# Whether a configuration's gain holds for each author of the harder set.
#   Rscript eval/rerank/by_author.R
source("eval/rerank/grid.R")
g <- c("main", "gemma")
configs <- list(before = list(vector_lanes = "main", k_rrf = 60, w_title = 1),
                "k 20" = list(w_title = 0, vector_lanes = g, k_rrf = 20),
                "k 10" = list(w_title = 0, vector_lanes = g, k_rrf = 10),
                "k 5"  = list(w_title = 0, vector_lanes = g, k_rrf = 5))
q <- sets$harder
out <- lapply(names(configs), function(n) {
  opts <- do.call(search_opts, c(configs[[n]], list(excerpt = FALSE)))
  m <- t(vapply(seq_len(nrow(q)), function(i) score(search_letters(q$input[i], idx, opts = opts)$letters$id %||% character(), q$targets[[i]]), numeric(4)))
  d <- data.frame(config = n, author = q$author, style = q$type, m)
  rbind(aggregate(cbind(first, top3, mrr) ~ config + author, d, function(x) round(mean(x), 2)),
        transform(aggregate(cbind(first, top3, mrr) ~ config + style, d, function(x) round(mean(x), 2)), author = paste("style:", style))[, c("config", "author", "first", "top3", "mrr")])
})
r <- do.call(rbind, out)
w <- reshape(r, idvar = "author", timevar = "config", direction = "wide")
print(w[, c("author", grep("^first", names(w), value = TRUE), grep("^top3", names(w), value = TRUE))], row.names = FALSE)
cat("\nquestions per author:\n"); print(table(q$author))
