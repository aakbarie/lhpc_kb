# Search over DHCS All Plan Letters, with no language model.
#
# A question goes in; ranked letters, each with its best page and a passage,
# come out, plus a short statement when the question has a factual answer
# the catalog and graph can give outright ("APL 21-012 was superseded by
# APL 23-032"). Nothing on this path calls a language model. The only model
# is the small embedding model that turns the question into a vector.
#
# The pipeline, in order:
#
#   1. Understand. Letter numbers named in the question ("APL 22-006",
#      "22-006"), a past date it asks about ("in 2019"), and what kind of
#      question it is (is X still in effect, what did X replace, which letter
#      covers Y). Shorthand is expanded, spelling is corrected against words
#      the letters actually use, and short queries get their acronyms
#      spelled out.
#   2. Retrieve, in two lanes. Meaning: the question's vector against every
#      passage (an exact scan; 12k passages take ~20 ms in DuckDB). Titles:
#      BM25 over the 480 letter titles, which is where "doula" or "street
#      medicine" is said most plainly. A third lane, BM25 over passage text,
#      is built into the index but off by default (see SEARCH_OPTS).
#   3. Fuse by reciprocal rank (k = 60, meaning weighted 2x), per letter.
#   4. Weigh what the graph knows. A letter something later superseded is
#      demoted unless the question named it. A question about a past date
#      keeps only letters issued by then and prefers those in force then.
#      Then spreading activation: personalised PageRank over the citation
#      and supersession graph, seeded with the top letters, so a letter the
#      leading candidates all cite or replace rises, and an isolated near-miss
#      does not. This is the small-world graph doing the ranking work; see
#      R/smallworld.R for why two hops reach most of it.
#   5. Pin. Letters named in the question go first. A superseded letter in
#      the results is followed by the letter in force now.
#   6. Collapse to pages: one row per letter, its best page, up to two more.
#   7. Excerpt: the sentences on the top page closest to the question.
#
# Usage:
#   Rscript -e 'source("R/search.R"); print_search(search_letters("Who qualifies for Enhanced Care Management?"))'

suppressPackageStartupMessages({ library(DBI); library(duckdb) })

local({
  d <- normalizePath(getwd(), winslash = "/")
  while (!file.exists(file.path(d, "plans", "registry.yml")) && dirname(d) != d)
    d <- dirname(d)
  for (f in c("fetch_common.R", "config.R", "lanes.R")) source(file.path(d, "R", f))
})

SEARCH_SOURCE <- "dhcs_apl"

#' Ranking settings. Each one is measured by eval/run_eval.R; the README
#' records what each is worth.
SEARCH_OPTS <- list(
  k_rrf = 10,               # reciprocal rank fusion constant: small, so a lane's first places count
                            # (at 60, three weak keyword agreements outvoted the vector lanes' first place)
  w_vector = 2,             # the meaning lanes count double
  w_title = 0,              # titles: not counted (cost 19 first places, won 4); still used to judge weak matches
  w_bm25 = 1,
  use_bm25 = TRUE,          # passage BM25 (~6 ms); off with KB_USE_BM25=0
  normalize = TRUE,         # shorthand, spelling, acronyms
  superseded_weight = 0.6,  # a later letter replaced it, and the question did not name it
  out_of_force_weight = 0.5,# as-of questions: not in force on the date asked about
  recency = 0.3,            # newest letters up to 30% above the oldest; a 1999 letter no one replaced rarely answers today's question
  graph_spread = 0,         # personalised PageRank from the top letters: off, see eval/graph (2 of 102 won, too few to tell)
  graph_seeds = 5,
  graph_mode = "ppr",       # "ppr": raw activation; "lift": activation over global PageRank
  # Time in the graph (eval/graph/README.md: none beat spreading without
  # it). Each applies only with graph_spread > 0.
  graph_tau = 0,            # years: a link between letters issued t years apart counts exp(-t / tau); 0 = every link alike
  graph_slice = FALSE,      # only letters in force at the question's date (today, unless it names one) gain
  graph_forward = FALSE,    # activation flows forward in time: from a letter to the later letters that cite or replace it
  graph_prior = 0,          # global PageRank (how cited a letter is)
  low_match = 0.42,         # best passage further than this: say nothing matched well
  use_as_of = TRUE,         # a question about a past date filters to letters issued by then
  pins = TRUE,              # named letters first; a superseded letter is followed by its successor
  vector_lanes = c("main", "gemma"), # embedding lanes to fuse (see VECTOR_LANES); a lane not built is skipped
  programs = TRUE,          # the program map: replacements, renamings, initiative components
  w_program = 1,
  excerpt = TRUE,
  excerpt_letters = 1,      # the quote comes from the first letter listed (measured: the right letter 0.63, against 0.53 from the top three)
  excerpt_passages = 3,     # its best three passages, so the right page of the right letter is among them
  excerpt_decay = 1         # with more letters: each place down the list scales a letter's sentences by this
)

#' Vector lanes. "main" is the index's own embeddings (nomic-embed-text, as
#' ingested). "gemma" is a second model's, built beside the index by
#' R/lanes.R (model: KB_EMBED_MODEL_2). Others are experiments written by
#' scripts/embed_experiment.R. Each has the query prefix its model's card
#' asks for; any can be used alone or fused with the rest.
VECTOR_LANES <- list(
  main = list(model = NULL, query_prefix = ""),
  gemma = list(model = function(cfg) lane_model(cfg, "gemma"), query_prefix = LANE_SPECS$gemma$query_prefix),
  "nomic-prefixed" = list(model = "nomic-embed-text", query_prefix = "search_query: "),
  # all-MiniLM-L6-v2 (22M), as published and fine-tuned on generated
  # questions (eval/finetune), served by Ollama under these names.
  minilm = list(model = "apl-minilm-base", query_prefix = ""),
  "minilm-apl" = list(model = "apl-minilm", query_prefix = ""))

lane_model_for <- function(spec, cfg) if (is.function(spec$model)) spec$model(cfg) else spec$model

search_opts <- function(...) {
  o <- utils::modifyList(SEARCH_OPTS, list(...))
  if (nzchar(Sys.getenv("KB_USE_BM25"))) o$use_bm25 <- Sys.getenv("KB_USE_BM25") %in% c("1", "true", "TRUE")
  if (nzchar(Sys.getenv("KB_GRAPH_SPREAD"))) o$graph_spread <- as.numeric(Sys.getenv("KB_GRAPH_SPREAD"))
  if (nzchar(Sys.getenv("KB_GRAPH_TAU"))) o$graph_tau <- as.numeric(Sys.getenv("KB_GRAPH_TAU"))
  if (nzchar(Sys.getenv("KB_GRAPH_SLICE"))) o$graph_slice <- Sys.getenv("KB_GRAPH_SLICE") %in% c("1", "true", "TRUE")
  if (nzchar(Sys.getenv("KB_GRAPH_FORWARD"))) o$graph_forward <- Sys.getenv("KB_GRAPH_FORWARD") %in% c("1", "true", "TRUE")
  o
}

# ---------------------------------------------------------------------------
# The index: everything search needs, loaded once and kept in memory.
# ---------------------------------------------------------------------------

.search_cache <- new.env()

#' Strip what DHCS appends to a letter's title, so the title says what the
#' letter is about. Supersession is shown from the graph, not from the title.
clean_title <- function(t) {
  t <- sub("^\\s*APL\\s*\\d{2}-\\d{3}[A-Za-z]?\\s*(\\(REVISED\\))?\\s*[:.\\-]?\\s*", "", t, ignore.case = TRUE)
  # After a supersession note, "APL 21-011 Member Notices: ..." lists the
  # letter's attachments, not its title.
  t <- sub("(\\))\\s+APL\\s*\\d{2}-\\d{3}\\b.*$", "\\1", t, perl = TRUE)
  # One level of nesting: "(Supersedes APLs 14-013 (Revised) and 14-012)".
  t <- gsub("\\((Supersedes|Supercedes|Supersede|Replaces)(?:[^()]|\\([^()]*\\))*\\)", "", t, ignore.case = TRUE, perl = TRUE)
  t <- sub("\\s*(Superseded|Supserseded|Supersceded|Replaced)\\s+(by|with).*$", "", t, ignore.case = TRUE)
  t <- sub("\\s+(AP[L]?\\s*\\d{2}-\\d{3}\\s+)?Attachments?\\b.*$", "", t)
  t <- sub("\\s*[-–]?\\s*RETIRED?\\s*$", "", t)
  t <- gsub("\\s+", " ", trimws(t))
  sub("[,;:]$", "", t)
}

#' The letter's own address on dhcs.ca.gov, over https (a few old catalog
#' entries say http, which a page served over https may not frame). Only a
#' dhcs.ca.gov address is used: the catalog is trusted, but the viewer frames
#' whatever this returns.
dhcs_url <- function(u) {
  if (length(u) != 1 || is.na(u) || !nzchar(u)) return(NULL)
  u <- sub("^http://", "https://", u)
  if (!grepl("^https://(www\\.)?dhcs\\.ca\\.gov/", u)) return(NULL)
  u
}

graph_path <- function(cfg) file.path(dirname(cfg$catalog), "lhpc_graph.duckdb")

#' Load (or reuse) the search index. Reloads when the store or graph file
#' changes on disk, so a rebuild is picked up without restarting the app.
apl_index <- function(cfg = kb_config(), refresh = FALSE) {
  stamp <- paste(file.mtime(c(cfg$store_path, graph_path(cfg))), collapse = "|")
  if (!refresh && identical(.search_cache$stamp, stamp) && !is.null(.search_cache$idx))
    return(.search_cache$idx)
  if (!is.null(.search_cache$idx$con))
    try(dbDisconnect(.search_cache$idx$con, shutdown = TRUE), silent = TRUE)
  idx <- build_index(cfg)
  .search_cache$idx <- idx
  .search_cache$stamp <- stamp
  idx
}

build_index <- function(cfg) {
  idx <- list(cfg = cfg, con = NULL)

  # Every letter DHCS lists, from the manifest, so a letter that is not in
  # the index yet can still be named as the one that replaced another.
  man <- file.path(kb_root(), "plans", "manifests", "dhcs_apl_archive.json")
  docs <- if (file.exists(man)) jsonlite::fromJSON(man, simplifyDataFrame = TRUE)$documents else NULL
  letters <- if (!is.null(docs)) data.frame(
    id = docs$policy_number, raw_title = docs$title, issued = docs$date_published,
    source_url = docs$source_url, archive_url = docs$archive_url,
    stringsAsFactors = FALSE) else data.frame(id = character(), raw_title = character(), issued = character(),
                                              source_url = character(), archive_url = character())

  if (file.exists(cfg$store_path)) {
    con <- tryCatch(suppressMessages(dbConnect(duckdb(), cfg$store_path, read_only = TRUE, array = "matrix")),
                    error = function(e) NULL)
    if (!is.null(con)) {
      have <- tryCatch(dbGetQuery(con, sprintf(
        "SELECT policy_number AS id, any_value(title) AS raw_title, any_value(date_published) AS issued,
                any_value(filename) AS filename, max(page_count) AS pages, count(*) AS passages
           FROM chunks WHERE plan_id = '%s' GROUP BY 1", SEARCH_SOURCE)), error = function(e) NULL)
      if (!is.null(have) && nrow(have)) {
        idx$con <- con
        idx$embed_dim <- kb_embed_dim_of(tryCatch(dbGetQuery(con, KB_EMBED_DIM_SQL)$data_type,
                                                  error = function(e) NA_character_))
        extra <- have[!have$id %in% letters$id, c("id", "raw_title", "issued"), drop = FALSE]
        if (nrow(extra)) { extra$source_url <- NA_character_; extra$archive_url <- NA_character_ }
        letters <- rbind(letters, extra)
        m <- match(letters$id, have$id)
        letters$filename <- have$filename[m]
        letters$pages <- have$pages[m]
        letters$passages <- ifelse(is.na(m), 0L, have$passages[m])
      } else dbDisconnect(con, shutdown = TRUE)
    }
  }
  if (is.null(letters$filename)) { letters$filename <- NA_character_; letters$pages <- NA_integer_; letters$passages <- 0L }
  letters <- letters[!duplicated(letters$id), , drop = FALSE]
  letters$title <- clean_title(letters$raw_title)
  letters$year <- as.integer(substr(letters$issued, 1, 4))
  letters$in_index <- letters$passages > 0
  letters <- letters[order(letters$issued, letters$id), , drop = FALSE]
  rownames(letters) <- NULL
  idx$letters <- letters

  # Supersession and citation, from the graph build.
  edges <- data.frame(source = character(), target = character(), type = character())
  gp <- graph_path(cfg)
  if (file.exists(gp)) {
    gcon <- tryCatch(suppressMessages(dbConnect(duckdb(), gp, read_only = TRUE)), error = function(e) NULL)
    if (!is.null(gcon)) {
      e <- tryCatch(dbGetQuery(gcon,
        "SELECT 'APL ' || replace(source, 'apl:', '') AS source,
                'APL ' || replace(target, 'apl:', '') AS target, relationship_type AS type
           FROM edges WHERE relationship_type IN ('supersedes', 'cites')
            AND source LIKE 'apl:%' AND target LIKE 'apl:%'"), error = function(e) NULL)
      dbDisconnect(gcon, shutdown = TRUE)
      if (!is.null(e)) edges <- e
    }
  }
  idx$edges <- edges
  sup <- edges[edges$type == "supersedes", c("source", "target"), drop = FALSE]
  names(sup) <- c("newer", "older")
  idx$sup <- sup
  idx$superseded_by <- split(sup$newer, sup$older)
  idx$supersedes <- split(sup$older, sup$newer)
  issued <- stats::setNames(letters$issued, letters$id)
  letters$until <- vapply(letters$id, function(id) {
    d <- stats::na.omit(issued[idx$superseded_by[[id]]])
    if (length(d)) min(d) else NA_character_
  }, "")
  # DHCS marks some letters "RETIRED" in their titles: withdrawn, with no
  # replacement named. Without the graph, nothing here knows whether any
  # other letter has been replaced, so no letter may be called current.
  retired <- grepl("RETIRED?\\s*$", letters$raw_title)
  idx$has_graph <- nrow(sup) > 0
  letters$status <- if (idx$has_graph)
    ifelse(letters$id %in% sup$older, "superseded", ifelse(retired, "retired", "current"))
  else ifelse(retired, "retired", "unknown")
  idx$letters <- letters
  searchable <- letters$id[letters$in_index]
  idx$replaced_searchable <- unique(sup$older[sup$newer %in% searchable])

  # The letter graph for spreading activation: undirected, because a letter
  # that cites the seed and a letter the seed cites are both related.
  idx$graph <- NULL; idx$prior <- NULL
  if (nrow(edges) && requireNamespace("igraph", quietly = TRUE)) {
    e <- edges[edges$source %in% letters$id & edges$target %in% letters$id &
               edges$source != edges$target, , drop = FALSE]
    # Years between the two letters' issue dates, for links that weaken
    # with time; a letter without a date is taken to be ten years off.
    d <- as.Date(letters$issued[match(e$source, letters$id)]) - as.Date(letters$issued[match(e$target, letters$id)])
    e$dt <- abs(as.numeric(d)) / 365.25
    e$dt[is.na(e$dt)] <- 10
    v <- data.frame(name = letters$id)
    g <- igraph::graph_from_data_frame(e[, c("source", "target", "dt")], directed = FALSE, vertices = v)
    g <- igraph::simplify(g, edge.attr.comb = list(dt = "min"))
    idx$graph <- g
    # The same links pointing forward in time, from the earlier letter (the
    # one cited or replaced) to the later one, for graph_forward. A link
    # between letters of the same date points both ways.
    later <- !is.na(d) & d < 0
    fw <- data.frame(from = ifelse(later, e$source, e$target), to = ifelse(later, e$target, e$source), dt = e$dt)
    same <- is.na(d) | d == 0
    fw <- rbind(fw, data.frame(from = e$source[same], to = e$target[same], dt = e$dt[same]))
    gf <- igraph::graph_from_data_frame(fw, directed = TRUE, vertices = v)
    idx$graph_fwd <- igraph::simplify(gf, edge.attr.comb = list(dt = "min"))
    pr <- igraph::page_rank(g, damping = 0.85)$vector
    idx$prior_raw <- pr
    idx$prior <- pr / max(pr)
  }

  # Title terms, for the title lane.
  idx$title_terms <- lapply(letters$title, function(t) unique(stem_terms(content_terms(t))))
  df <- table(unlist(idx$title_terms))
  idx$title_idf <- log(1 + (nrow(letters) - as.numeric(df) + 0.5) / (as.numeric(df) + 0.5))
  names(idx$title_idf) <- names(df)
  idx$title_len <- lengths(idx$title_terms)

  idx$programs <- load_programs(letters)
  idx$vocab <- if (!is.null(idx$con)) corpus_vocab(idx$con, cfg) else integer()
  idx$words <- if (!is.null(idx$con)) corpus_words(idx$con, cfg) else character()
  idx$embed_ok <- NA
  idx
}

#' The program map (plans/programs.yml): which programs replaced which,
#' which were renamed, which belong to an initiative. Each program gets a
#' regex for spotting it in a question and the letters whose titles name it.
load_programs <- function(letters) {
  path <- file.path(kb_root(), "plans", "programs.yml")
  if (!file.exists(path)) return(list())
  y <- yaml::read_yaml(path)$programs
  esc <- function(x) gsub("([][{}().^$+*?|\\\\/])", "\\\\\\1", x, perl = TRUE)
  acr <- function(name) {
    hit <- names(ACRONYMS)[tolower(ACRONYMS) == tolower(name)]
    if (length(hit)) paste0("\\b", toupper(hit), "s?\\b") else character()
  }
  progs <- lapply(y, function(p) {
    names_all <- c(p$name, unlist(p$formerly))
    rx <- paste(c(sprintf("\\b%ss?\\b", esc(names_all)), if (!is.null(p$pattern)) p$pattern,
                  unlist(lapply(names_all, acr))), collapse = "|")
    title_rx <- paste(c(sprintf("\\b%ss?\\b", esc(names_all)), if (!is.null(p$pattern)) p$pattern), collapse = "|")
    ok <- grepl(paste0("(?i)", title_rx), letters$title, perl = TRUE)
    if (!is.null(p$not_before)) ok <- ok & !is.na(letters$issued) & letters$issued >= p$not_before
    p$rx <- rx
    p$letters <- letters$id[ok]
    p$formerly_rx <- if (length(p$formerly)) paste(sprintf("\\b%ss?\\b", esc(unlist(p$formerly))), collapse = "|")
    p
  })
  names(progs) <- vapply(y, `[[`, "", "name")
  for (n in names(progs)) {
    progs[[n]]$replaced_by <- names(progs)[vapply(progs, function(p) n %in% unlist(p$replaces), logical(1))]
    progs[[n]]$parts <- names(progs)[vapply(progs, function(p) identical(p$part_of, n), logical(1))]
  }
  progs
}

#' "APL 21-012 p.1: The WPC Pilots ..." -> the quoted text and a citation.
evidence_cite <- function(e) {
  m <- regmatches(e, regexec("^(APL \\d{2}-\\d{3}) p\\.(\\d+): (.*)$", e))[[1]]
  if (!length(m)) return(list(text = e, id = NA_character_, page = NA_integer_))
  list(text = m[4], id = m[2], page = as.integer(m[3]))
}

#' The letter that governs a program now (or on the date asked about):
#' its newest letter that is in force, preferring one with text to search.
program_letter <- function(idx, prog, as_of = NULL) {
  ids <- prog$letters
  if (!length(ids)) return(character())
  L <- idx$letters[idx$letters$id %in% ids, , drop = FALSE]
  live <- if (is.null(as_of)) L$status %in% c("current", "unknown") else in_force(idx, L$id, as_of)
  L <- L[live, , drop = FALSE]
  if (!nrow(L)) return(character())
  L <- L[order(!L$in_index, L$issued, decreasing = c(FALSE, TRUE), method = "radix"), , drop = FALSE]
  L$id[1]
}

#' What the program map says about the programs a question names: letters
#' to lead with (and why), and plain statements with the letter that says so.
program_links <- function(idx, q, intent, as_of = NULL) {
  out <- list(lead = character(), because = character(), statements = character(), boost = character())
  if (!length(idx$programs)) return(out)
  asked <- names(idx$programs)[vapply(idx$programs, function(p) grepl(p$rx, q, perl = TRUE, ignore.case = !grepl("\\b[A-Z]{2,}s?\\\\b", p$rx)), logical(1))]
  # A narrower name inside a broader one ("Initial Health Assessment" inside a
  # question about the Initial Health Appointment) is not a second program.
  if (!length(asked)) return(out)
  wants_parts <- grepl("(?i)\\b(programs?|components?|parts?|include|includes|implement|initiatives?|under)\\b", q, perl = TRUE)
  wants_next <- intent == "successor" || grepl("(?i)replaced|happened|now|instead|still|currently|called", q, perl = TRUE)
  lead <- function(id, why) if (length(id) && !id %in% out$lead) {
    out$lead <<- c(out$lead, id); out$because[id] <<- why
  }
  say <- function(text, ev = NULL) {
    if (!is.null(ev) && length(ev)) {
      e <- evidence_cite(ev[[1]])
      if (!is.na(e$id)) text <- sprintf("%s (%s, page %d)", text, e$id, e$page)
    }
    out$statements <<- c(out$statements, text)
  }
  for (n in asked) {
    p <- idx$programs[[n]]
    if (!is.null(as_of) && !is.null(p$start) && p$start > format(as_of[2])) next
    if (!is.null(p$formerly_rx) && grepl(p$formerly_rx, q, perl = TRUE, ignore.case = TRUE) &&
        !grepl(sprintf("(?i)\\b%s\\b", p$name), q, perl = TRUE)) {
      id <- program_letter(idx, p, as_of)
      say(sprintf("%s are now called %s%s.", paste(unlist(p$formerly), collapse = " / "), n,
                  if (length(id)) sprintf("; the letter that sets their requirements is %s", id) else ""),
          Filter(function(e) grepl("(?i)previously|formerly|referred", e, perl = TRUE), unlist(p$evidence)))
      lead(id, sprintf("%s, formerly %s", n, paste(unlist(p$formerly), collapse = " / ")))
    }
    if (length(p$replaced_by) && (wants_next || !is.null(p$end))) {
      for (s in p$replaced_by) {
        id <- program_letter(idx, idx$programs[[s]], as_of)
        lead(id, sprintf("%s replaced %s", s, n))
      }
      ended <- if (!is.null(p$end)) sprintf(" ended %s;", long_date(p$end)) else ""
      say(sprintf("%s%s %s replaced it.", n, ended, paste(p$replaced_by, collapse = " and ")),
          unlist(p$evidence) %||% unlist(idx$programs[[p$replaced_by[1]]]$evidence))
    }
    if (length(p$parts) && (wants_parts || identical(p$kind, "initiative"))) {
      ids <- character()
      for (part in p$parts) {
        id <- program_letter(idx, idx$programs[[part]], as_of)
        if (length(id)) { lead(id, sprintf("part of %s", n)); ids <- c(ids, sprintf("%s (%s)", part, id)) }
      }
      if (length(ids)) say(sprintf("%s components with their own letters: %s.", n, paste(ids, collapse = "; ")))
    }
    out$boost <- c(out$boost, p$letters)
  }
  out$lead <- utils::head(out$lead, 6)
  out
}

#' Word counts over the passage text, cached beside the store: the
#' vocabulary spelling is corrected against. Only words the letters use can
#' be suggested, so a correction can never invent a term.
corpus_vocab <- function(con, cfg) {
  cache <- file.path(dirname(cfg$store_path), "search_vocab.rds")
  if (file.exists(cache) && file.mtime(cache) >= file.mtime(cfg$store_path))
    return(readRDS(cache))
  txt <- tryCatch(dbGetQuery(con, sprintf("SELECT text FROM chunks WHERE plan_id = '%s'", SEARCH_SOURCE))$text,
                  error = function(e) character())
  w <- unlist(regmatches(tolower(txt), gregexpr("[a-z][a-z'-]{2,}", tolower(txt))))
  v <- sort(table(w), decreasing = TRUE)
  v <- v[v >= 3]
  out <- stats::setNames(as.integer(v), names(v))
  try(saveRDS(out, cache), silent = TRUE)
  out
}

#' Every word the letters use, however rarely, so the search can say a word
#' appears nowhere in them only when that is true. Cached beside the index.
corpus_words <- function(con, cfg) {
  cache <- file.path(dirname(cfg$store_path), "search_words.rds")
  if (file.exists(cache) && file.mtime(cache) >= file.mtime(cfg$store_path))
    return(readRDS(cache))
  txt <- tryCatch(dbGetQuery(con, sprintf("SELECT text FROM chunks WHERE plan_id = '%s'", SEARCH_SOURCE))$text,
                  error = function(e) character())
  out <- sort(unique(unlist(regmatches(tolower(txt), gregexpr("[a-z0-9][a-z0-9'+-]*", tolower(txt))))))
  try(saveRDS(out, cache), silent = TRUE)
  out
}

# ---------------------------------------------------------------------------
# 1. Understanding the question
# ---------------------------------------------------------------------------

#' Names in the question that appear nowhere in the letters: "Texas",
#' "TRICARE", "OSHA". A word counts as a name when it is typed with a
#' capital, or, at the start of a sentence, in capitals throughout. A
#' question about another state's program or another agency's rule is the
#' commonest question the letters cannot answer, and these words say so
#' more reliably than any score: on the harder question set this flags 4 of
#' the 8 unanswerable questions and none of the 102 answerable ones.
unknown_names <- function(q, idx) {
  if (!length(idx$words)) return(character())
  m <- gregexpr("[A-Za-z][A-Za-z0-9'+-]*", q)[[1]]
  if (m[1] < 0) return(character())
  toks <- regmatches(q, list(m))[[1]]
  starts <- vapply(as.integer(m), function(at) {
    before <- trimws(substr(q, 1, at - 1))
    !nzchar(before) || grepl("[.?!:;]$", before)
  }, TRUE)
  toks <- gsub("'s$|[-+']+$", "", toks)
  name <- grepl("^[A-Z]", toks) & nchar(toks) >= 3 & (!starts | !grepl("[a-z]", toks))
  out <- character()
  for (w in unique(toks[name])) {
    lw <- tolower(w)
    if (lw %in% STOPWORDS || lw %in% names(ACRONYMS) || lw %in% idx$words || sub("s$", "", lw) %in% idx$words) next
    if (grepl("-", w)) {
      # "Viagra-type": name the part that is missing.
      parts <- strsplit(w, "-")[[1]]
      parts <- parts[grepl("^[A-Z]", parts) & nchar(parts) >= 3 & !tolower(parts) %in% idx$words]
      out <- c(out, parts)
    } else out <- c(out, w)
  }
  unique(out)
}

STOPWORDS <- c("a", "an", "and", "are", "as", "at", "be", "by", "can", "do", "does", "for", "from",
  "has", "have", "how", "i", "if", "in", "into", "is", "it", "its", "may", "must", "my", "of", "on",
  "or", "our", "should", "that", "the", "their", "them", "there", "these", "they", "this", "to",
  "was", "we", "what", "when", "where", "which", "who", "whom", "why", "will", "with", "would",
  "you", "your", "about", "any", "all", "still", "now", "currently", "covers", "cover", "tell",
  "me", "apl", "apls", "letter", "letters", "dhcs", "plan", "plans", "mcp", "mcps", "medi-cal",
  "require", "requires", "required", "requirement", "requirements", "say", "says", "set", "sets",
  "described", "describe", "describes", "governs", "governed", "govern")

# Shorthand a provider types in a hurry, and what the letters call it.
SHORTHAND <- c(
  "b/t" = "between", "w/" = "with", "w/o" = "without", "auth" = "authorization",
  "auths" = "authorizations", "appt" = "appointment", "appts" = "appointments",
  "req" = "requirement", "reqs" = "requirements", "mbr" = "member", "mbrs" = "members",
  "prov" = "provider", "provs" = "providers", "elig" = "eligibility", "mgmt" = "management",
  "svc" = "service", "svcs" = "services", "tx" = "treatment", "dx" = "diagnosis",
  "peds" = "pediatric", "transpo" = "transportation", "info" = "information",
  "behav" = "behavioral", "bh" = "behavioral health", "mh" = "mental health",
  "er" = "emergency", "ed" = "emergency department", "oon" = "out-of-network",
  "f2f" = "face-to-face", "telemed" = "telehealth")

# Acronyms the letters use, spelled out. Expanded only on short queries, the
# way a reader would type "ECM" alone; a long question already has context.
ACRONYMS <- c(
  ecm = "enhanced care management", cs = "community supports", ilos = "in lieu of services",
  nemt = "non-emergency medical transportation", nmt = "non-medical transportation",
  iha = "initial health appointment", chw = "community health worker",
  epsdt = "early and periodic screening diagnostic and treatment", bht = "behavioral health treatment",
  ccs = "california children's services", wcm = "whole child model", snf = "skilled nursing facility",
  ltc = "long-term care", nsmhs = "non-specialty mental health services",
  smhs = "specialty mental health services", sud = "substance use disorder", dmc = "drug medi-cal",
  phm = "population health management", noa = "notice of action", nar = "notice of appeal resolution",
  um = "utilization management", pa = "prior authorization", tar = "treatment authorization request",
  dme = "durable medical equipment", pcp = "primary care provider", fqhc = "federally qualified health center",
  rhc = "rural health clinic", ihs = "indian health service", mou = "memorandum of understanding",
  hhp = "health homes program", wpc = "whole person care", coc = "continuity of care",
  ffs = "fee-for-service", dsnp = "dual eligible special needs plan", cbas = "community-based adult services",
  mssp = "multipurpose senior services program", pace = "program of all-inclusive care for the elderly",
  pip = "performance improvement project", eqro = "external quality review organization",
  mcas = "managed care accountability set", spd = "seniors and persons with disabilities",
  lep = "limited english proficient", calaim = "california advancing and innovating medi-cal",
  mlr = "medical loss ratio", ccm = "complex case management", tcs = "transitional care services",
  dmhc = "department of managed health care", phe = "public health emergency",
  mat = "medication assisted treatment", ihss = "in-home supportive services",
  aba = "applied behavior analysis", gac = "gender-affirming care", meds = "medi-cal eligibility data system",
  mcmc = "medi-cal managed care", lgbtq = "lesbian gay bisexual transgender queer",
  hie = "health information exchange", sdoh = "social drivers of health", rc = "regional center",
  icf = "intermediate care facility", cbo = "community-based organization", tcm = "targeted case management")

content_terms <- function(x) {
  w <- unlist(strsplit(gsub("[^a-z0-9' -]+", " ", tolower(x)), "[ ]+"))
  w <- gsub("^[-']+|[-']+$", "", w)
  w[nchar(w) > 1 & !w %in% STOPWORDS & !grepl("^\\d+$", w)]
}

#' A light stemmer: enough to meet "appeals" with "appeal" and "transitioning"
#' with "transition", without a dependency. Words are cut to their first
#' seven letters after dropping a plural or verb ending.
stem_terms <- function(w) {
  w <- sub("(ies)$", "y", w)
  w <- sub("(sses)$", "ss", w)
  w <- sub("([^s])s$", "\\1", w)
  w <- sub("(ing|ed)$", "", w)
  substr(w, 1, 7)
}

#' A question as the browser sent it, made safe to search: one string, valid
#' UTF-8, no control characters, at most `max` characters. Anything else
#' (a list, two values, bytes that are not text) becomes "" or its first
#' readable value, never an error that ends the reader's session.
clean_query <- function(x, max = 500) {
  x <- tryCatch(as.character(unlist(x))[1], error = function(e) NA_character_)
  if (!length(x) || is.na(x)) return("")
  x <- iconv(x, "UTF-8", "UTF-8", sub = "")
  if (is.na(x)) return("")
  x <- gsub("[[:cntrl:]]+", " ", x, perl = TRUE)
  x <- trimws(gsub("\\s+", " ", x, perl = TRUE))
  if (nchar(x) > max) x <- substr(x, 1, max)
  x
}

#' Letter numbers named in the question. "APL 22-006", "apl22-006", "22-006".
#' Not "PL 10-013" (the older Policy Letter series) and not a year range
#' such as "2025-2027".
named_ids <- function(q) {
  m <- gregexpr("(?i)(\\b[a-z]{1,4}\\s?)?(?<![\\d-])(\\d{2})\\s?-\\s?(\\d{3})(?![\\d-])", q, perl = TRUE)
  hits <- regmatches(q, m)[[1]]
  if (!length(hits)) return(character())
  out <- character()
  for (h in hits) {
    pre <- tolower(trimws(sub("(?i)^([a-z]{1,4})?.*$", "\\1", h, perl = TRUE)))
    if (pre %in% c("pl", "dpl", "mmcd")) next
    num <- regmatches(h, regexpr("\\d{2}\\s?-\\s?\\d{3}", h))
    out <- c(out, paste("APL", gsub("\\s", "", num)))
  }
  unique(out)
}

#' Looser ways people write a letter number, kept only when the letter
#' exists: "APL 22-6", "APL 23032", "2023-032", and a bare "23032". A five-
#' digit number that is not a letter (a ZIP code) is ignored.
loose_ids <- function(q, known_ids) {
  out <- character()
  m <- regmatches(q, gregexpr("(?i)\\bapl\\s?(\\d{2})\\s?-\\s?(\\d{1,2})\\b", q, perl = TRUE))[[1]]
  for (h in m) {
    p <- regmatches(h, regexec("(\\d{2})\\s?-\\s?(\\d{1,2})", h))[[1]]
    out <- c(out, sprintf("APL %s-%03d", p[2], as.integer(p[3])))
  }
  m <- regmatches(q, gregexpr("(?<![\\d-])(?:19|20)(\\d{2})\\s?-\\s?(\\d{3})(?![\\d-])", q, perl = TRUE))[[1]]
  for (h in m) out <- c(out, sprintf("APL %s-%s", substr(h, 3, 4), sub(".*-\\s?", "", h)))
  m <- regmatches(q, gregexpr("(?<![\\d-])(\\d{2})(\\d{3})(?![\\d-])", q, perl = TRUE))[[1]]
  for (h in m) out <- c(out, sprintf("APL %s-%s", substr(h, 1, 2), substr(h, 3, 5)))
  intersect(unique(out), known_ids)
}

#' The date range a question asks about: "in 2019" is the year, "in mid-2020"
#' or "as of March 1, 2021" one day. NULL when it names no date, or one
#' recent enough to mean now. Ported from apl_agent.
question_as_of <- function(q, today = Sys.Date(), first = TRUE) {
  day <- function(y, m, d) as.Date(sprintf("%s-%02d-%02d", y, as.integer(m), as.integer(d)))
  months <- paste(month.name, collapse = "|")
  at <- c(iso = NA, dated = NA, year = NA)
  find <- function(rx, key) {
    m <- regexec(rx, q, perl = TRUE)
    if (m[[1]][1] > 0) at[key] <<- m[[1]][1]
    regmatches(q, m)[[1]]
  }
  iso <- find("\\b((?:19|20)\\d{2})-(\\d{2})-(\\d{2})\\b", "iso")
  dated <- find(sprintf("(?i)\\b(?:as of|in|on|during|by)\\s+(%s)\\s+(?:(\\d{1,2}),?\\s+)?((?:19|20)\\d{2})\\b", months), "dated")
  year <- find("(?i)\\b(?:as of|in|during|by)\\s+(?:the\\s+)?(?:(early|mid|late)[- ]?)?((?:19|20)\\d{2})\\b(?!\\s*[-–/]\\s*\\d)", "year")
  # A question that names two dates frames itself with the first: "in 2010,
  # what was due ... after the report that went out in October 2009?" asks
  # about 2010. Without `first`, a fuller date always won.
  if (first && sum(!is.na(at)) > 1) {
    keep <- names(which.min(at))
    if (keep != "iso") iso <- character()
    if (keep != "dated") dated <- character()
  }
  out <- if (length(iso)) {
    rep(day(iso[2], iso[3], iso[4]), 2)
  } else if (length(dated)) {
    mo <- match(tolower(dated[2]), tolower(month.name))
    first <- day(dated[4], mo, 1)
    if (nzchar(dated[3])) rep(day(dated[4], mo, dated[3]), 2)
    else c(first, seq(first, by = "month", length.out = 2)[2] - 1)
  } else if (length(year)) {
    y <- year[3]; part <- tolower(year[2])
    if (part == "early") c(day(y, 1, 1), day(y, 4, 30))
    else if (part == "mid") rep(day(y, 7, 1), 2)
    else if (part == "late") c(day(y, 9, 1), day(y, 12, 31))
    else c(day(y, 1, 1), day(y, 12, 31))
  } else return(NULL)
  if (out[2] > today - 180) return(NULL)
  out
}

as_of_text <- function(as_of) {
  if (as_of[1] == as_of[2]) paste("on", long_date(as_of[1]))
  else if (format(as_of[1], "%m-%d") == "01-01" && format(as_of[2], "%m-%d") == "12-31" &&
           format(as_of[1], "%Y") == format(as_of[2], "%Y")) paste("in", format(as_of[1], "%Y"))
  else paste("between", format(as_of[1]), "and", format(as_of[2]))
}

#' What kind of question this is. Decides which statement, if any, heads
#' the response; ranking is the same for all of them.
question_intent <- function(q, named) {
  ql <- tolower(q)
  if (length(named)) {
    if (grepl("\\bdid\\b.{0,60}\\b(replace|supersede)|\\b(replaced|superseded) (by )?which|which (letter|apl)s? did|what did .{0,40}(replace|supersede)", ql))
      return("lineage")
    if (grepl("in effect|still (current|valid|active|apply|good|in force)|is it current|superseded|replaced|outdated|out of date|current\\?|what replaced|which letter applies|still the|latest", ql))
      return("status")
  }
  if (grepl("what replaced|replaced the|happened to|now called|called now|now governs|which letter now", ql)) return("successor")
  if (grepl("^(which|what) (all plan letter|apl|letter)|\\bwhich (all plan letter|apl|letter)\\b", ql)) return("lookup")
  "content"
}

#' Normalise the text that goes to retrieval. Returns the text and what was
#' changed, so the change can be shown in the trace (never silently).
normalize_question <- function(q, idx, short_words = 3) {
  changes <- character()
  toks <- strsplit(q, "\\s+")[[1]]
  low <- tolower(gsub("[?.,;:!]+$", "", toks))
  for (i in seq_along(toks)) {
    s <- SHORTHAND[low[i]]
    if (!is.na(s)) { changes <- c(changes, sprintf("%s -> %s", toks[i], s)); toks[i] <- s }
  }
  # Spelling, against the letters' own words. Only lower-case words (a
  # capitalised word is usually a name: "Texas" is not a typo for "texts"),
  # only when the word appears nowhere in the letters, and only to a word
  # they use often. Short words are left alone: "copay" is one edit from
  # "copy", and a five-letter word has too many neighbours to guess at.
  if (length(idx$vocab)) {
    vw <- names(idx$vocab)
    for (i in seq_along(toks)) {
      w <- gsub("[^A-Za-z'-]", "", toks[i])
      if (nchar(w) < 6 || grepl("[A-Z]", w)) next
      if (w %in% vw || w %in% names(ACRONYMS) || w %in% STOPWORDS) next
      cand <- vw[startsWith(vw, substr(w, 1, 2)) & abs(nchar(vw) - nchar(w)) <= 2 & idx$vocab >= 10]
      if (!length(cand)) next
      d <- utils::adist(w, cand)[1, ]
      lim <- if (nchar(w) <= 7) 1 else 2
      if (min(d) > lim) next
      best <- cand[d == min(d)][1]
      changes <- c(changes, sprintf("%s -> %s", toks[i], best))
      toks[i] <- best
    }
  }
  out <- paste(toks, collapse = " ")
  words <- content_terms(out)
  if (length(words) <= short_words) {
    ac <- ACRONYMS[intersect(tolower(words), names(ACRONYMS))]
    if (length(ac)) {
      changes <- c(changes, sprintf("%s = %s", toupper(names(ac)), ac))
      out <- paste(out, paste(ac, collapse = " "))
    }
  }
  list(text = out, changes = changes)
}

# ---------------------------------------------------------------------------
# 2. Retrieval lanes
# ---------------------------------------------------------------------------

#' The question as a vector. Ollama is asked to keep the model loaded
#' (keep_alive = -1): reloading it costs most of a second on every search
#' that follows a pause. NULL when no embedder answers; search then runs on
#' titles (and BM25, if enabled) alone.
embed_question <- function(text, cfg, model = NULL) {
  # A question asked again (a suggestion, a shared link, a resubmission)
  # reuses its vector: the same model and text always give the same one.
  key <- if (length(text) == 1) paste(model %||% main_embed_model(cfg), text, sep = "\r")
  if (!is.null(key) && !is.null(hit <- .search_cache$qvec[[key]])) return(hit)
  v <- embed_question_now(text, cfg, model)
  if (!is.null(key) && !is.null(v)) {
    if (!is.list(.search_cache$qvec) || length(.search_cache$qvec) >= 500)
      .search_cache$qvec <- utils::tail(.search_cache$qvec %||% list(), 250)
    .search_cache$qvec[[key]] <- v
  }
  v
}

embed_question_now <- function(text, cfg, model = NULL) {
  if (identical(cfg$embed_provider, "ollama") || !is.null(model)) {
    model <- model %||% (if (nzchar(cfg$embed_model)) cfg$embed_model else "nomic-embed-text")
    # After a failure, rest that model for a minute rather than make every
    # search wait out the timeout; search runs without it meanwhile, and
    # says so if it was the only one. Kept per model, so an optional second
    # model that is missing never rests the main one.
    if (!is.list(.search_cache$embed_down)) .search_cache$embed_down <- list()
    down <- .search_cache$embed_down[[model]]
    if (!is.null(down) && Sys.time() < down) return(NULL)
    r <- tryCatch(
      httr2::request(paste0(sub("/+$", "", cfg$ollama_base_url), "/api/embed")) |>
        httr2::req_body_json(list(model = model, input = as.list(text), keep_alive = -1)) |>
        httr2::req_timeout(8) |> httr2::req_perform() |> httr2::resp_body_json(simplifyVector = TRUE),
      error = function(e) NULL)
    if (is.null(r) || is.null(r$embeddings)) {
      .search_cache$embed_down[[model]] <- Sys.time() + 60
      return(NULL)
    }
    .search_cache$embed_down[[model]] <- NULL
    return(r$embeddings)
  }
  # Hosted: one try, short timeout, like Ollama above. Keep the reason, so
  # the page can say "out of credits" rather than "did not answer".
  v <- tryCatch(kb_embedder(cfg, tries = 1L, timeout = 8)(text), error = function(e) e)
  if (inherits(v, "error")) {
    note_embed_problem(kb_embed_failure(v, cfg))
    return(NULL)
  }
  v
}

#' Remember why the meaning lane is off, and log it once per new reason
#' rather than once per search. search_letters() clears both once the lane
#' works again.
note_embed_problem <- function(p) {
  if (!identical(p$detail, .search_cache$embed_logged))
    message("[search] meaning lane off: ", p$detail)
  .search_cache$embed_logged <- p$detail
  .search_cache$embed_problem <- p
  invisible(p)
}

#' A lane's vectors held in memory at unit length, with each passage's
#' letter, page and date, so an exact scan is one matrix product: ~5 ms for
#' 12k passages, against ~19 ms for DuckDB's scan. About 70 MB per lane;
#' KB_VECTORS_IN_MEMORY=0 scans in DuckDB instead. Loaded on first use and
#' again when the file changes.
lane_matrix <- function(idx, lane, file, from) {
  if (identical(idx$cfg$vectors_in_memory, FALSE)) return(NULL)
  key <- paste(file, file.mtime(file))
  hit <- .search_cache$mem[[lane]]
  if (!is.null(hit) && identical(hit$key, key)) return(hit)
  r <- tryCatch(dbGetQuery(idx$con, sprintf(
    "SELECT x.doc_id, x.chunk_id, e.policy_number AS id, e.page, e.date_published AS issued, x.embedding
       FROM %s x JOIN embeddings e ON e.doc_id = x.doc_id AND e.chunk_id = x.chunk_id
      WHERE e.plan_id = '%s' ORDER BY x.doc_id, x.chunk_id", from, SEARCH_SOURCE)), error = function(e) NULL)
  if (is.null(r) || !nrow(r)) return(NULL)
  M <- as.matrix(r$embedding)
  M <- M / pmax(sqrt(rowSums(M^2)), 1e-12)
  r$embedding <- NULL
  if (!is.list(.search_cache$mem)) .search_cache$mem <- list()
  .search_cache$mem[[lane]] <- list(key = key, meta = r, M = M)
  .search_cache$mem[[lane]]
}

#' Cosine distance from the question to every passage in a lane held in memory.
matrix_scan <- function(m, qv, max_issued = NULL) {
  v <- m$meta
  v$d <- 1 - as.numeric(m$M %*% (qv / sqrt(sum(qv^2))))
  if (!is.null(max_issued)) v <- v[!is.na(v$issued) & v$issued <= max_issued, , drop = FALSE]
  v$issued <- NULL
  v
}

#' Cosine distance from the question to every passage, exactly. An HNSW
#' index would be faster still, but an exact scan of 12k passages is ~5 ms
#' in memory, always correct, and takes any filter without a recall penalty.
vector_lane <- function(idx, qv, max_issued = NULL) {
  m <- lane_matrix(idx, "main", idx$cfg$store_path, "embeddings")
  if (!is.null(m) && ncol(m$M) == length(qv)) return(matrix_scan(m, qv, max_issued))
  lit <- paste0("[", paste(sprintf("%.7g", qv), collapse = ","), "]::FLOAT[", length(qv), "]")
  where <- sprintf("plan_id = '%s'", SEARCH_SOURCE)
  if (!is.null(max_issued)) where <- paste0(where, sprintf(" AND date_published <= '%s'", max_issued))
  dbGetQuery(idx$con, sprintf(
    "SELECT doc_id, chunk_id, policy_number AS id, page, array_cosine_distance(embedding, %s) AS d
       FROM chunks WHERE %s", lit, where))
}

#' The same scan over a second lane's table, attached read-only. NULL when
#' the lane is not built, or does not match this index and model.
#' The file a second lane is searched from, or NULL when there is none to
#' search: not built, built with another model, or older than the index.
#' Checked before the question is embedded for that lane, so a lane that
#' cannot be used never costs a call to its model.
side_lane_path <- function(idx, tag) {
  path <- lane_path(idx$cfg, tag)
  if (!file.exists(path)) path <- file.path(dirname(idx$cfg$store_path), "experiments", paste0(tag, ".duckdb"))
  if (!file.exists(path)) return(NULL)
  if (tag %in% names(LANE_SPECS)) {
    key <- paste(path, file.mtime(path), file.mtime(idx$cfg$store_path))
    if (!identical(.search_cache$lane_key[[tag]], key)) {
      .search_cache$lane_ok[[tag]] <- isTRUE(lane_fresh(idx$cfg, tag)$ok)
      .search_cache$lane_key[[tag]] <- key
      # A rebuilt lane is a new file: let go of the old one.
      a <- paste0("x_", gsub("[^a-z0-9]", "_", tolower(tag)))
      if (a %in% dbGetQuery(idx$con, "SELECT database_name FROM duckdb_databases()")$database_name)
        try(dbExecute(idx$con, sprintf("DETACH %s", a)), silent = TRUE)
    }
    if (!isTRUE(.search_cache$lane_ok[[tag]])) return(NULL)
  }
  path
}

side_lane <- function(idx, tag, qv, max_issued = NULL) {
  path <- side_lane_path(idx, tag)
  if (is.null(path)) return(NULL)
  alias <- paste0("x_", gsub("[^a-z0-9]", "_", tolower(tag)))
  have <- dbGetQuery(idx$con, "SELECT database_name FROM duckdb_databases()")$database_name
  if (!alias %in% have) dbExecute(idx$con, sprintf("ATTACH '%s' AS %s (READ_ONLY)", path, alias))
  m <- lane_matrix(idx, tag, path, paste0(alias, ".emb"))
  if (!is.null(m) && ncol(m$M) == length(qv)) return(matrix_scan(m, qv, max_issued))
  lit <- paste0("[", paste(sprintf("%.7g", qv), collapse = ","), "]::FLOAT[", length(qv), "]")
  where <- sprintf("e.plan_id = '%s'", SEARCH_SOURCE)
  if (!is.null(max_issued)) where <- paste0(where, sprintf(" AND e.date_published <= '%s'", max_issued))
  dbGetQuery(idx$con, sprintf(
    "SELECT x.doc_id, x.chunk_id, e.policy_number AS id, e.page, array_cosine_distance(x.embedding, %s) AS d
       FROM %s.emb x JOIN embeddings e ON e.doc_id = x.doc_id AND e.chunk_id = x.chunk_id WHERE %s",
    lit, alias, where))
}

#' BM25 over titles. Each title is short, so this is mostly IDF: a rare
#' word in the question that a title shares is strong evidence.
title_lane <- function(idx, text, ids = idx$letters$id) {
  q <- unique(stem_terms(content_terms(text)))
  q <- q[q %in% names(idx$title_idf)]
  if (!length(q)) return(stats::setNames(numeric(), character()))
  k1 <- 1.2; b <- 0.75; avg <- mean(idx$title_len[idx$title_len > 0])
  keep <- idx$letters$id %in% ids
  s <- vapply(which(keep), function(i) {
    hit <- q[q %in% idx$title_terms[[i]]]
    if (!length(hit)) return(0)
    sum(idx$title_idf[hit] * (k1 + 1) / (1 + k1 * (1 - b + b * idx$title_len[i] / avg)))
  }, 0)
  names(s) <- idx$letters$id[keep]
  s <- s[s > 0]
  sort(s, decreasing = TRUE)
}

#' BM25 over passage text, from the full-text index ragnar builds.
#'
#' Computed as one aggregate over the index's own tables rather than through
#' its match_bm25() macro. The macro is evaluated once per passage, which
#' costs ~340 ms on 12k passages; the aggregate touches only the postings of
#' the question's terms and takes ~6 ms, with the same tokenising (lower
#' case, letters only, English stopwords, Porter stems) and the standard
#' k1 = 1.2, b = 0.75.
BM25_SQL <- "
WITH q AS (
  SELECT DISTINCT stem(w, 'porter') AS term
    FROM (SELECT unnest(string_split_regex(trim(regexp_replace(lower(strip_accents(?)), '[^a-z]+', ' ', 'g')), ' ')) AS w)
   WHERE w <> '' AND w NOT IN (SELECT sw FROM fts_main_chunks.stopwords)),
qt AS (SELECT d.termid, d.df FROM fts_main_chunks.dict d JOIN q ON d.term = q.term),
tf AS (SELECT t.docid, t.termid, count(*) AS tf FROM fts_main_chunks.terms t JOIN qt USING (termid) GROUP BY 1, 2),
st AS (SELECT num_docs, avgdl FROM fts_main_chunks.stats),
sc AS (
  SELECT doc.name AS chunk_id,
         sum(ln((st.num_docs - qt.df + 0.5) / (qt.df + 0.5) + 1) * tf.tf * 2.2 /
             (tf.tf + 1.2 * (1 - 0.75 + 0.75 * doc.len / st.avgdl))) AS s
    FROM tf JOIN qt USING (termid) JOIN fts_main_chunks.docs doc ON doc.docid = tf.docid CROSS JOIN st
   GROUP BY 1 ORDER BY s DESC LIMIT %d)
SELECT e.doc_id, e.chunk_id, e.policy_number AS id, e.page, sc.s
  FROM sc JOIN embeddings e ON e.chunk_id = sc.chunk_id
 WHERE e.plan_id = '%s' ORDER BY sc.s DESC"

bm25_lane <- function(idx, text, top_k = 80) {
  r <- tryCatch(dbGetQuery(idx$con, sprintf(BM25_SQL, as.integer(top_k), SEARCH_SOURCE), params = list(text)),
                error = function(e) NULL)
  if (is.null(r) || !nrow(r)) return(NULL)
  r$rank <- seq_len(nrow(r))
  r
}

# ---------------------------------------------------------------------------
# 3-5. Fusion, the graph, pins
# ---------------------------------------------------------------------------

rrf <- function(ids, k) stats::setNames(1 / (k + seq_along(ids)), ids)

add_scores <- function(acc, s, w) {
  if (!length(s)) return(acc)
  s <- s * w
  new <- setdiff(names(s), names(acc))
  acc[new] <- 0
  acc[names(s)] <- acc[names(s)] + s
  acc
}

#' Personalised PageRank from the seed letters, scaled so the strongest
#' non-seed letter is 1. Spreading activation in one call: activation starts
#' at the seeds in proportion to their scores and flows along citation and
#' supersession links, decaying at each hop (damping 0.85).
spread_activation <- function(idx, seeds, mode = "lift", tau = 0, forward = FALSE) {
  g <- if (isTRUE(forward) && !is.null(idx$graph_fwd)) idx$graph_fwd else idx$graph
  seeds <- seeds[names(seeds) %in% igraph::V(g)$name & seeds > 0]
  if (!length(seeds)) return(NULL)
  w <- if (tau > 0) exp(-igraph::E(g)$dt / tau) else NULL
  p <- stats::setNames(numeric(igraph::vcount(g)), igraph::V(g)$name)
  p[names(seeds)] <- seeds / sum(seeds)
  pr <- igraph::page_rank(g, personalized = p, damping = 0.85, weights = w)$vector
  # Raw personalised PageRank favours hubs: a letter cited by a hundred
  # others collects activation from any seed. Dividing by its global
  # PageRank, on the same links, keeps what is specific to THIS question's
  # neighbourhood.
  if (identical(mode, "lift")) {
    glob <- if (is.null(w) && identical(g, idx$graph)) idx$prior_raw[names(pr)]
            else igraph::page_rank(g, damping = 0.85, weights = w)$vector
    pr <- pr / pmax(glob, 1e-9)
  }
  pr / max(pr)
}

#' Follow "superseded by" to the letters in force now (or on the date).
successors_in_force <- function(idx, id, as_of = NULL) {
  seen <- character(); frontier <- id; out <- character()
  L <- idx$letters
  while (length(frontier)) {
    cur <- frontier[1]; frontier <- frontier[-1]
    for (nxt in idx$superseded_by[[cur]]) {
      if (nxt %in% seen) next
      seen <- c(seen, nxt)
      row <- L[L$id == nxt, , drop = FALSE]
      if (!nrow(row)) next
      if (is.null(as_of)) {
        if (row$status == "current") out <- c(out, nxt) else frontier <- c(frontier, nxt)
      } else if (in_force(idx, nxt, as_of)) {
        out <- c(out, nxt)
      } else if (is.na(row$issued) || row$issued <= format(as_of[2])) {
        frontier <- c(frontier, nxt)
      }
    }
  }
  unique(out)
}

#' "replaced APL X" when it did so directly; "current version of APL X"
#' when one or more letters came in between.
succession_note <- function(new, old, idx) {
  if (new %in% (idx$superseded_by[[old]] %||% character())) sprintf("replaced %s", old)
  else sprintf("current version of %s", old)
}

#' Was each letter in force at some point in the date range?
in_force <- function(idx, ids, as_of) {
  L <- idx$letters[match(ids, idx$letters$id), , drop = FALSE]
  (is.na(L$issued) | L$issued <= format(as_of[2])) & (is.na(L$until) | L$until > format(as_of[1]))
}

# ---------------------------------------------------------------------------
# 6-7. Pages and the excerpt
# ---------------------------------------------------------------------------

passage_text <- function(idx, keys) {
  if (!nrow(keys)) return(character())
  # The chunks view slices every document's text before it can filter, which
  # costs ~300 ms; asking the base tables for the few rows wanted takes ~2.
  r <- dbGetQuery(idx$con, sprintf(
    "SELECT e.doc_id, e.chunk_id, d.text[e.start:e.end] AS text
       FROM embeddings e JOIN documents d ON d.doc_id = e.doc_id
      WHERE e.doc_id IN (%s) AND e.chunk_id IN (%s)",
    paste(unique(as.integer(keys$doc_id)), collapse = ","), paste(unique(as.integer(keys$chunk_id)), collapse = ",")))
  r$text[match(paste(keys$doc_id, keys$chunk_id), paste(r$doc_id, r$chunk_id))]
}

strip_headers <- function(text) {
  t <- gsub("[[:space:]]+", " ", text)
  t <- gsub("(?i)ALL PLAN LETTER \\d{2}-\\d{3}( \\(REVISED\\))?( SUPERSEDES [A-Z0-9 ,&-]+?)? Page \\d+( of \\d+)?", " ", t, perl = TRUE)
  t <- gsub("(?i)\\bPage \\d+ of \\d+\\b", " ", t, perl = TRUE)
  gsub(" {2,}", " ", t)
}

#' A passage cut at DHCS's running headers ("ALL PLAN LETTER 22-008 Page
#' 15"), each piece with the page it is on. A passage that starts on page 14
#' and runs onto 15 is two pieces, so a sentence quoted from the second is
#' cited as page 15.
page_segments <- function(text, page) {
  if (is.na(text)) return(list(text = character(), page = integer()))
  hdr <- "(?i)ALL\\s+PLAN\\s+LETTER\\s+\\d{2}-\\d{3}(?:\\s+\\(REVISED\\))?(?:\\s+SUPERSEDES\\s+[A-Z0-9 ,&-]+?)?\\s+Page\\s+(\\d+)"
  m <- gregexpr(hdr, text, perl = TRUE)[[1]]
  if (m[1] < 0) return(list(text = text, page = as.integer(page)))
  starts <- c(1L, as.integer(m))
  ends <- c(as.integer(m) - 1L, nchar(text))
  cs <- attr(m, "capture.start")[, 1]; cl <- attr(m, "capture.length")[, 1]
  pages <- c(as.integer(page), as.integer(substring(text, cs, cs + cl - 1L)))
  # Never earlier than the page the passage starts on (a cover page's own
  # numbering can lag), and never a jump of more than one page per header.
  pages <- pmax(pages, as.integer(page))
  list(text = substring(text, starts, ends), page = pages)
}

split_sentences <- function(text) {
  t <- strip_headers(text)
  s <- unlist(strsplit(t, "(?<=[.;:!?])\\s+(?=[A-Z(•●\\d])|\\s+(?=[•●▪]\\s)", perl = TRUE))
  s <- trimws(s)
  # A footnote marker extracted onto the front of a sentence ("16 The timely
  # access standard ...") is not part of it.
  s <- sub("^\\d{1,2}\\s+(?=[A-Z][a-z])", "", s, perl = TRUE)
  keep <- which(nchar(s) >= 25 & !garbled(s))
  out <- s[keep]
  out <- ifelse(nchar(out) > 420, paste0(substr(out, 1, 417), "..."), out)
  # Where each kept sentence stood, so a quote joins only neighbours.
  attr(out, "pos") <- keep
  out
}

#' "April 8, 2021": no padded day, on every platform.
long_date <- function(d) sub(" 0?([0-9]+),", " \\1,", format(as.Date(d), "%B %d, %Y"))

#' Text extracted from a revised letter whose struck-through words sit on
#' top of the new ones: the two layers interleave ("clarifies the (MCPs) of
#' the updated dataset ... threshold andand clarifies"). Such a sentence is
#' not quoted. Signs: the same three words recurring within one sentence,
#' and words fused together ("andand", "inSection").
garbled <- function(s) {
  vapply(s, function(x) {
    w <- tolower(strsplit(gsub("[^A-Za-z0-9 ]", " ", x), "\\s+")[[1]])
    w <- w[nzchar(w)]
    # A legitimate sentence may repeat a phrase once or twice ("W&I section
    # 14197.7(e) ... W&I section 14197.7(g)"); overlaid layers repeat many.
    n_rep <- 0; rep3 <- 0
    if (length(w) >= 12) {
      tri <- paste(head(w, -2), w[-c(1, length(w))], w[-(1:2)])
      n_rep <- length(tri) - length(unique(tri))
      rep3 <- n_rep / length(tri)
    }
    toks <- strsplit(x, "\\s+")[[1]]
    fused <- sum(grepl("^[a-z]{2,}[A-Z][a-z]{2,}$", toks)) +
             sum(grepl("^([a-z]{2,4})\\1$", toks) & !toks %in% c("papa", "mama"))
    (n_rep >= 4 && rep3 > 0.12) || fused >= 2
  }, logical(1), USE.NAMES = FALSE)
}

#' A table or form flattened into one run of text ("Provider Type
#' Appointment Type Timely Access Standard 16 PCP/Specialist Urgent Care
#' appointment, no 48 hours ..."): long, and almost without the small words
#' a sentence needs. Among the harder set's quote candidates it catches
#' calendars, drug lists and notice templates.
tableish <- function(s, min_words = 30, share = 0.08) {
  fw <- c("the", "a", "an", "of", "to", "and", "in", "for", "is", "are", "be", "must", "that", "with", "by",
          "or", "as", "on", "shall", "will", "may", "this", "which", "their", "its", "it", "from", "at", "not")
  vapply(s, function(x) {
    w <- tolower(strsplit(gsub("[^A-Za-z ]", " ", x), "\\s+")[[1]])
    w <- w[nzchar(w)]
    length(w) > 0 && length(strsplit(x, "\\s+")[[1]]) >= min_words && mean(w %in% fw) < share
  }, TRUE, USE.NAMES = FALSE)
}

#' The sentences a quote may be taken from: each with the passage it came
#' from, the page it is on, and where it stood. The sentence store
#' (build_sentences() in R/lanes.R) is built from this same split, so a
#' sentence search would quote is a sentence the store holds.
excerpt_sentences <- function(text, page = rep(NA_integer_, length(text))) {
  segs <- lapply(seq_along(text), function(j) page_segments(text[j], page[j]))
  per <- lapply(segs, function(g) lapply(g$text, split_sentences))
  list(s = as.character(unlist(lapply(per, function(pp) unlist(lapply(pp, as.character))))),
       src = unlist(lapply(seq_along(per), function(j) rep(j, sum(lengths(per[[j]]))))),
       pg = unlist(lapply(seq_along(per), function(j) rep(segs[[j]]$page, lengths(per[[j]])))),
       pos = unlist(lapply(per, function(pp) unlist(lapply(pp, function(x) attr(x, "pos") %||% integer())))))
}

#' A fragment of a list ("3) Enhanced Coordination of Care;") matches the
#' words but says nothing; only whole statements are quoted, or embedded.
QUOTE_MIN_WORDS <- 8L

sentence_key <- function(s) vapply(s, digest::digest, "", algo = "md5", serialize = FALSE, USE.NAMES = FALSE)

#' The sentence store, attached to the index's connection, or NULL when there
#' is none built with the model that embeds questions. Re-checked only when
#' the file changes; a rebuilt store is a new file, so the old one is let go.
sentence_store <- function(idx) {
  path <- lane_path(idx$cfg, "sentences")
  if (!file.exists(path)) return(NULL)
  key <- paste(path, file.mtime(path))
  have <- function() dbGetQuery(idx$con, "SELECT database_name FROM duckdb_databases()")$database_name
  if (!identical(.search_cache$sent_key, key)) {
    if ("x_sentences" %in% have()) try(dbExecute(idx$con, "DETACH x_sentences"), silent = TRUE)
    meta <- lane_meta(path)
    .search_cache$sent_ok <- !is.null(meta) && identical(meta$model, main_embed_model(idx$cfg))
    .search_cache$sent_key <- key
  }
  if (!isTRUE(.search_cache$sent_ok)) return(NULL)
  if (!"x_sentences" %in% have())
    ok <- tryCatch(dbExecute(idx$con, sprintf("ATTACH '%s' AS x_sentences (READ_ONLY)", path)), error = function(e) NULL)
  "x_sentences"
}

#' Vectors for sentences, one row each: from the sentence store where it has
#' them, embedded now where it does not (a letter added since the store was
#' built). A row stays NA only when neither has it.
sentence_vectors <- function(idx, s) {
  out <- NULL
  hits <- 0L
  db <- if (!is.null(idx$con)) sentence_store(idx)
  if (!is.null(db)) {
    k <- sentence_key(s)
    r <- tryCatch(dbGetQuery(idx$con, sprintf("SELECT md5, embedding FROM %s.sent WHERE md5 IN (%s)",
                                              db, paste0("'", unique(k), "'", collapse = ","))),
                  error = function(e) NULL)
    if (!is.null(r) && nrow(r)) {
      em <- as.matrix(r$embedding)
      i <- match(k, r$md5)
      out <- matrix(NA_real_, length(s), ncol(em))
      out[!is.na(i), ] <- em[i[!is.na(i)], , drop = FALSE]
      hits <- sum(!is.na(i))
    }
  }
  miss <- if (is.null(out)) seq_along(s) else which(is.na(out[, 1]))
  if (length(miss)) {
    v <- embed_question(s[miss], idx$cfg)
    if (!is.null(v) && nrow(v) == length(miss) && (is.null(out) || ncol(v) == ncol(out))) {
      if (is.null(out)) out <- matrix(NA_real_, length(s), ncol(v))
      out[miss, ] <- v
    }
  }
  attr(out, "stored") <- hits
  out
}

#' The sentences on the top page that answer the question best: closest in
#' meaning, with shared words as a tie-breaker. Sentence vectors come from
#' the sentence store, so a search embeds only its question.
best_excerpt <- function(idx, question, text, qv = NULL, n = 2, weight = rep(1, length(text)),
                         page = rep(NA_integer_, length(text))) {
  # Several passages may compete: each sentence remembers which passage and
  # which page it came from, and a passage's weight (lower for a letter no
  # longer in effect) scales its sentences' scores.
  x <- excerpt_sentences(text, page)
  s <- x$s; src <- x$src; pg <- x$pg; pos <- x$pos
  if (!length(s)) return(NULL)
  terms <- unique(stem_terms(content_terms(question)))
  lex <- vapply(s, function(x) {
    st <- stem_terms(content_terms(x))
    if (!length(terms)) 0 else mean(terms %in% st)
  }, 0)
  words <- lengths(strsplit(s, "\\s+"))
  quotable <- which(words >= QUOTE_MIN_WORDS)
  sem <- rep(0, length(s))
  stored <- 0L
  if (!is.null(qv) && length(quotable)) {
    sv <- sentence_vectors(idx, s[quotable])
    if (!is.null(sv) && ncol(sv) == length(qv)) {
      sim <- as.numeric(sv %*% qv) / (sqrt(rowSums(sv^2)) * sqrt(sum(qv^2)))
      sem[quotable] <- ifelse(is.na(sim), 0, sim)
      stored <- attr(sv, "stored")
    }
  }
  score <- (sem + 0.3 * lex) * weight[src]
  score[words < QUOTE_MIN_WORDS] <- -Inf
  # A table flattened into text quotes badly, but may be the only place a
  # number is stated (the timely access standards are a table): it competes
  # at a discount rather than not at all.
  tb <- tableish(s)
  score[tb] <- score[tb] * 0.9
  # A letter's memo heading ("... ALL PLAN LETTER 22-008 SUPERSEDES ... TO:
  # ALL MEDI-CAL MANAGED CARE HEALTH PLANS SUBJECT: ...") names the letter
  # and its topic, so it matches many questions, and says nothing.
  score[grepl("\\bTO:\\s+ALL\\b|\\bSUBJECT:|\\bFROM:\\s|ALL PLAN LETTER \\d{2}-\\d{3}\\s+(\\(REVISED\\)\\s+)?SUPERSEDES", s, perl = TRUE)] <- -Inf
  if (all(!is.finite(score))) return(NULL)
  i <- which.max(score)
  pick <- i
  # The next sentence joins only from the same page, so the quote has one page.
  if (n > 1 && i < length(s) && src[i + 1] == src[i] && identical(pg[i + 1], pg[i]) &&
      pos[i + 1] == pos[i] + 1L && nchar(s[i]) < 160)
    pick <- c(i, i + 1)
  list(text = paste(s[pick], collapse = " "), from = src[i], page = pg[i],
       sentences = length(quotable), stored = stored)
}

#' Under a quote from a letter no longer in effect: say so, there.
excerpt_note <- function(r) {
  switch(r$status %||% "",
    superseded = sprintf("From a letter DHCS has since replaced with %s.", r$superseded_by),
    retired = "From a letter DHCS lists as retired.",
    NULL)
}

#' A letter's own statement of what it is for, from its first page.
purpose_excerpt <- function(idx, row) {
  if (!nrow(row) || !isTRUE(row$in_index)) return(NULL)
  r <- dbGetQuery(idx$con, sprintf(
    "SELECT d.text[e.start:e.end] AS text, e.page FROM embeddings e JOIN documents d ON d.doc_id = e.doc_id
      WHERE e.plan_id = '%s' AND e.policy_number = '%s' AND e.page <= 2 ORDER BY e.page, e.chunk_id LIMIT 4",
    SEARCH_SOURCE, gsub("'", "''", row$id)))
  for (i in seq_len(nrow(r))) {
    s <- split_sentences(r$text[i])
    hit <- grep("(?i)purpose of this (All Plan Letter|APL|letter)|this (APL|All Plan Letter) (provides|informs|clarifies|establishes)", s, perl = TRUE)
    if (length(hit)) return(list(id = row$id, page = r$page[i], filename = row$filename,
                                 html = htmltools::htmlEscape(s[hit[1]])))
  }
  NULL
}

#' A window of passage text around the first question term, terms marked.
#' Returns HTML: the text and the question are both escaped before the
#' marks go in.
highlight <- function(text, question, width = 300, around = TRUE) {
  terms <- unique(content_terms(question))
  terms <- terms[nchar(terms) > 2]
  flat <- strip_headers(text)
  start <- 1L
  if (around) {
    for (t in terms) {
      p <- regexpr(t, tolower(flat), fixed = TRUE)
      if (p > 0) { start <- max(1L, p - 90L); break }
    }
  }
  frag <- substr(flat, start, start + width)
  frag <- htmltools::htmlEscape(frag)
  # One pass with every term at once, so a later term ("mark") never matches
  # inside a tag an earlier one inserted, and never right after "&", so a
  # term like "amp" cannot split an entity such as "&amp;".
  stems <- unique(stem_terms(terms))
  stems <- stems[nzchar(stems)]
  if (length(stems)) {
    esc <- gsub("([][{}().^$+*?|\\\\])", "\\\\\\1", stems[order(-nchar(stems))], perl = TRUE)
    frag <- gsub(sprintf("(?<![&#\\w])((?:%s)[a-z]*)", paste(esc, collapse = "|")), "<mark>\\1</mark>",
                 frag, perl = TRUE, ignore.case = TRUE)
  }
  paste0(if (start > 1) "…", frag, if (nchar(flat) > start + width) "…")
}

# ---------------------------------------------------------------------------
# The whole search
# ---------------------------------------------------------------------------

#' Search the letters.
#'
#' Returns a list: the question as understood, a `statement` when the
#' catalog or graph answers it outright, an `excerpt` from the best page,
#' `letters` (one row per letter, ranked), `passages` (the pages a written
#' answer may draw on) and a `trace` of timings and decisions for the
#' evaluation and for debugging. Nothing in it comes from a language model.
search_letters <- function(question, idx = apl_index(), k = 8, opts = search_opts()) {
  t_start <- Sys.time()
  tick <- function() { t <- as.numeric(Sys.time() - t_start) * 1000; t_start <<- Sys.time(); round(t, 1) }
  q <- clean_query(question)
  res <- list(question = q, letters = NULL, statement = NULL, excerpt = NULL, passages = NULL,
              notice = NULL, trace = list())
  if (!nzchar(q)) return(res)
  L <- idx$letters

  # 1. understand
  named <- unique(c(named_ids(q), loose_ids(q, L$id)))
  known <- intersect(named, L$id)
  unknown <- setdiff(named, L$id)
  as_of <- if (isTRUE(opts$use_as_of)) question_as_of(q, first = !isFALSE(opts$as_of_first)) else NULL
  intent <- question_intent(q, known)
  norm <- if (isTRUE(opts$normalize)) normalize_question(q, idx) else list(text = q, changes = character())
  res[c("named", "unknown", "as_of", "intent")] <- list(known, unknown, as_of, intent)
  res$trace$understand_ms <- tick()
  res$trace$normalized <- norm$text
  res$trace$changes <- norm$changes

  # Nothing to search on: no letter number and only words like "the" or "!!!".
  if (!length(named) && is.null(as_of) && !length(content_terms(q))) {
    res$notice <- "too_vague"
    return(res)
  }

  if (is.null(idx$con)) {
    res$notice <- "no_index"
    res$statement <- statement_for(res, idx, NULL)
    return(res)
  }

  # 2. retrieve
  max_issued <- if (!is.null(as_of)) format(as_of[2]) else NULL
  eligible <- L$id[L$in_index & (is.null(max_issued) | (!is.na(L$issued) & L$issued <= (max_issued %||% "9999")))]
  # Meaning: one or more embedding lanes, each ranked and fused. The first
  # lane's distances also choose each letter's best page.
  acc <- stats::setNames(numeric(), character())
  best_d <- NA_real_
  vec <- NULL; qv <- NULL
  for (lane in opts$vector_lanes) {
    spec <- VECTOR_LANES[[lane]]
    if (is.null(spec)) next
    model <- lane_model_for(spec, idx$cfg)
    if (!identical(lane, "main") && (!nzchar(model %||% "") || is.null(side_lane_path(idx, lane)))) next
    v_q <- embed_question(paste0(spec$query_prefix, norm$text), idx$cfg, model)
    if (is.null(v_q)) next
    v_q <- v_q[1, ]
    # A question vector of another length cannot be compared with the index
    # (DuckDB refuses the query). Skip the lane and say why; words still work.
    if (identical(lane, "main")) {
      bad <- kb_embed_mismatch(idx$embed_dim %||% NA_integer_, length(v_q), idx$cfg)
      if (!is.null(bad)) { note_embed_problem(bad); next }
    }
    v <- if (identical(lane, "main")) vector_lane(idx, v_q, max_issued) else side_lane(idx, lane, v_q, max_issued)
    if (is.null(v) || !nrow(v)) next
    v <- v[order(v$d), , drop = FALSE]
    if (is.null(vec)) { vec <- v; qv <- v_q; best_d <- v$d[1] }
    first <- v[!duplicated(v$id), , drop = FALSE]
    acc <- add_scores(acc, rrf(first$id, opts$k_rrf), opts$w_vector)
  }
  res$trace$embedded <- !is.null(qv)
  if (is.null(qv)) res$trace$embed_problem <- .search_cache$embed_problem
  else .search_cache$embed_problem <- .search_cache$embed_logged <- NULL
  res$trace$vector_ms <- tick()
  # Titles: counted in the ranking only when weighted (measured: they cost
  # more first places than they win, see eval/rerank/README.md), but a
  # question whose words a title shares is never called a weak match.
  tl <- title_lane(idx, norm$text, eligible)
  if (length(tl) && opts$w_title > 0) acc <- add_scores(acc, rrf(names(tl), opts$k_rrf), opts$w_title)
  bm <- NULL
  if (isTRUE(opts$use_bm25) || is.null(vec)) {
    bm <- bm25_lane(idx, norm$text)
    if (!is.null(bm)) {
      if (!is.null(max_issued)) bm <- bm[bm$id %in% eligible, , drop = FALSE]
      ids <- unique(bm$id)
      acc <- add_scores(acc, rrf(ids, opts$k_rrf), opts$w_bm25)
    }
  }
  prog <- if (isTRUE(opts$programs)) program_links(idx, q, intent, as_of) else NULL
  if (length(prog$boost)) {
    # The program's own letters, current first: a lane like the others.
    pl <- L[L$id %in% intersect(prog$boost, eligible), , drop = FALSE]
    pl <- pl[order(pl$status != "current", pl$issued, decreasing = c(FALSE, TRUE), method = "radix"), , drop = FALSE]
    acc <- add_scores(acc, rrf(pl$id, opts$k_rrf), opts$w_program)
  }
  res$programs <- prog
  res$trace$lexical_ms <- tick()
  acc <- acc[names(acc) %in% eligible]
  if (!length(acc) && !length(known)) {
    res$notice <- "no_match"
    res$statement <- statement_for(res, idx, NULL)
    return(res)
  }

  # 4. what the graph knows
  base <- acc
  years <- L$year[match(names(acc), L$id)]
  span <- max(1, max(L$year, na.rm = TRUE) - 1998)
  acc <- acc * (1 + opts$recency * pmax(0, years - 1998) / span)
  if (is.null(as_of)) {
    # Only when the letter that replaced it is in the index: if DHCS's newer
    # letter has not been saved yet, the older one is still the best text
    # there is, and it is shown with its replacement named.
    stale <- (names(acc) %in% idx$replaced_searchable |
              names(acc) %in% idx$letters$id[idx$letters$status == "retired"]) & !names(acc) %in% known
    acc[stale] <- acc[stale] * opts$superseded_weight
  } else {
    out <- !in_force(idx, names(acc), as_of) & !names(acc) %in% known
    acc[out] <- acc[out] * opts$out_of_force_weight
  }
  if (!is.null(idx$graph) && opts$graph_spread > 0 && length(acc)) {
    seeds <- utils::head(sort(acc, decreasing = TRUE), opts$graph_seeds)
    act <- spread_activation(idx, seeds, opts$graph_mode, opts$graph_tau, opts$graph_forward)
    if (!is.null(act)) {
      a <- act[names(acc)]; a[is.na(a)] <- 0
      if (isTRUE(opts$graph_slice)) {
        # As in the currency rule: a letter whose replacement is not in the
        # index yet is still the best text there is.
        live <- if (is.null(as_of)) !(names(acc) %in% idx$replaced_searchable |
                                      names(acc) %in% idx$letters$id[idx$letters$status == "retired"])
                else in_force(idx, names(acc), as_of)
        a[!live] <- 0
      }
      acc <- acc * (1 + opts$graph_spread * a)
    }
  }
  if (!is.null(idx$prior) && opts$graph_prior > 0) {
    p <- idx$prior[names(acc)]; p[is.na(p)] <- 0
    acc <- acc * (1 + opts$graph_prior * p)
  }
  res$trace$graph_ms <- tick()

  # 5. pins: named letters first, then the letters the question leads to
  ranked <- names(sort(acc, decreasing = TRUE))
  # When the question asks what replaced a letter, or what a letter
  # replaced, the letter that answers it goes first and the named one next.
  lead <- character()
  because <- stats::setNames(character(), character())
  if (isTRUE(opts$pins)) for (id in known) {
    answer <- character()
    if (intent %in% c("status", "successor")) {
      answer <- successors_in_force(idx, id, as_of)
      because[answer] <- vapply(answer, succession_note, "", idx = idx, old = id)
    } else if (intent == "lineage") {
      answer <- idx$supersedes[[id]] %||% character()
      because[answer] <- sprintf("replaced by %s", id)
    }
    lead <- c(lead, answer, id)
    because[id] <- "named in the question"
  }
  if (isTRUE(opts$pins) && length(prog$lead)) {
    new <- setdiff(prog$lead, lead)
    lead <- c(lead, new)
    because[new] <- prog$because[new]
  }
  order_ids <- unique(c(lead, ranked))
  top <- utils::head(order_ids, k)
  # A superseded letter is followed by the one in force now.
  inject <- 0
  out <- character()
  for (id in top) {
    out <- c(out, id)
    if (inject >= 3 || !isTRUE(opts$pins)) next
    st <- L$status[L$id == id]
    stale <- if (is.null(as_of)) identical(st, "superseded") else !in_force(idx, id, as_of)
    if (stale) for (s in successors_in_force(idx, id, as_of)) {
      if (s %in% out || s %in% top[seq_len(match(id, top))]) next
      out <- c(out, s); inject <- inject + 1
      if (is.na(because[s])) because[s] <- succession_note(s, id, idx)
    }
  }
  top <- utils::head(unique(out), k + 3)
  res$trace$pins_ms <- tick()

  # 6. pages
  rows <- lapply(top, function(id) {
    lr <- L[L$id == id, , drop = FALSE]
    pages <- NULL
    if (!is.null(vec)) {
      v <- vec[vec$id == id, , drop = FALSE]
      v <- v[!duplicated(v$page), , drop = FALSE]
      pages <- utils::head(v, 3)
    } else if (!is.null(bm)) {
      v <- bm[bm$id == id, , drop = FALSE]
      pages <- utils::head(v[!duplicated(v$page), , drop = FALSE], 3)
    }
    data.frame(id = id, title = lr$title, issued = lr$issued, status = lr$status,
               source_url = lr$source_url %||% NA_character_,
               until = lr$until, in_index = lr$in_index, filename = lr$filename %||% NA_character_,
               superseded_by = paste(idx$superseded_by[[id]] %||% character(), collapse = ", "),
               supersedes = paste(idx$supersedes[[id]] %||% character(), collapse = ", "),
               because = unname(because[id]) %||% NA_character_,
               page = if (!is.null(pages) && nrow(pages)) pages$page[1] else NA_integer_,
               more_pages = if (!is.null(pages) && nrow(pages) > 1) paste(pages$page[-1], collapse = ",") else "",
               doc_id = if (!is.null(pages) && nrow(pages)) pages$doc_id[1] else NA_integer_,
               chunk_id = if (!is.null(pages) && nrow(pages)) pages$chunk_id[1] else NA_integer_,
               d = if (!is.null(pages) && nrow(pages) && !is.null(pages$d)) pages$d[1] else NA_real_,
               stringsAsFactors = FALSE)
  })
  letters <- do.call(rbind, rows)
  has <- !is.na(letters$doc_id)
  letters$text <- NA_character_
  if (any(has)) letters$text[has] <- passage_text(idx, letters[has, c("doc_id", "chunk_id")])
  letters$snippet <- ifelse(is.na(letters$text), "", vapply(letters$text, function(t)
    if (is.na(t)) "" else highlight(t, norm$text), "", USE.NAMES = FALSE))
  letters$score <- round(acc[letters$id], 5)
  res$letters <- letters
  res$trace$pages_ms <- tick()

  # The pages a written answer may draw on: the top letters' best pages.
  res$passages <- letters[has, c("id", "title", "issued", "status", "superseded_by", "page", "text"), drop = FALSE]

  # 7. excerpt and statement
  res$low_match <- !is.na(best_d) && best_d > opts$low_match && !length(known) && !length(tl)
  res$absent <- if (length(known)) character() else unknown_names(q, idx)
  first <- letters[has, , drop = FALSE]
  purpose <- NULL
  if (isTRUE(opts$excerpt) && (intent %in% c("status", "lineage", "successor") || just_number(q)) && length(lead) && nrow(first)) {
    # "Is X still in effect?" is answered by the statement; the passage worth
    # showing is what the answering letter says it is for.
    purpose <- purpose_excerpt(idx, letters[letters$id == lead[1], , drop = FALSE])
    if (!is.null(purpose)) res$excerpt <- purpose
  }
  if (is.null(purpose) && isTRUE(opts$excerpt) && nrow(first) && !res$low_match && !length(res$absent)) {
    # The best sentence on the first letter's best pages (excerpt_letters
    # more letters can compete, at a discount for each place down). Measured
    # on the harder set, quoting from the first letter's three best passages
    # finds the right letter and page more often than one passage from each
    # of the top three. A letter named in the question keeps the box.
    cand <- if (length(known) && first$id[1] %in% known) first[1, , drop = FALSE] else utils::head(first, opts$excerpt_letters)
    # A letter no longer in effect competes at a discount: in effect today,
    # or, for a question about a date, on that date.
    cur <- if (is.null(as_of)) !cand$status %in% c("superseded", "retired") else in_force(idx, cand$id, as_of)
    cand$w <- ifelse(cur, 1, 0.8) * opts$excerpt_decay^(seq_len(nrow(cand)) - 1)
    if (opts$excerpt_passages > 1 && !is.null(vec)) {
      # More of each letter's best passages, in the order the vector lane put them.
      more <- do.call(rbind, lapply(seq_len(nrow(cand)), function(j) {
        v <- vec[vec$id == cand$id[j] & vec$chunk_id != cand$chunk_id[j], , drop = FALSE]
        v <- utils::head(v[!duplicated(v$chunk_id), , drop = FALSE], opts$excerpt_passages - 1)
        if (!nrow(v)) return(NULL)
        r <- cand[rep(j, nrow(v)), , drop = FALSE]
        r$doc_id <- v$doc_id; r$chunk_id <- v$chunk_id; r$page <- v$page; r$w <- r$w * 0.95
        r
      }))
      if (!is.null(more)) {
        more$text <- passage_text(idx, more[, c("doc_id", "chunk_id")])
        cand <- rbind(cand, more)
      }
    }
    ex <- best_excerpt(idx, norm$text, cand$text, qv, weight = cand$w, page = cand$page)
    res$trace$excerpt_sentences <- ex$sentences
    res$trace$excerpt_stored <- ex$stored
    if (!is.null(ex)) {
      r <- cand[ex$from, , drop = FALSE]
      res$excerpt <- list(id = r$id, page = if (is.na(ex$page)) r$page else ex$page, filename = r$filename,
                          html = highlight(ex$text, norm$text, width = 1000, around = FALSE),
                          note = excerpt_note(r))
    }
  }
  res$statement <- statement_for(res, idx, letters)
  res$trace$excerpt_ms <- tick()
  res$trace$best_distance <- best_d
  res$trace$total_ms <- sum(unlist(res$trace[grep("_ms$", names(res$trace))]))
  res
}

#' The plain statement that heads the response, when there is one. Built
#' from the catalog and the graph only, so it is either right or visibly
#' missing; it is never a guess.
statement_for <- function(res, idx, letters) {
  L <- idx$letters
  newest <- L[nrow(L), , drop = FALSE]
  label <- function(id) {
    r <- L[L$id == id, , drop = FALSE]
    if (!nrow(r)) return(id)
    # A letter DHCS names but no longer lists has neither title nor date.
    paste0(id, if (!is.na(r$title) && nzchar(r$title)) paste0(", ", r$title),
           if (!is.na(r$issued) && nzchar(r$issued)) sprintf(" (issued %s)", long_date(r$issued)))
  }
  issued_of <- stats::setNames(L$issued, L$id)
  # "superseded by APL 14-008 on July 10, 2014 and APL 16-012 on September
  # 27, 2016": each replacement with its own date.
  replaced_by <- function(id) {
    by <- idx$superseded_by[[id]] %||% character()
    d <- issued_of[by]
    by <- by[order(d, na.last = TRUE)]; d <- issued_of[by]
    paste(ifelse(is.na(d) | !nzchar(d), by, paste(by, "on", vapply(d, function(x) if (is.na(x)) "" else long_date(x), ""))),
          collapse = " and ")
  }
  out <- character()
  for (u in res$unknown %||% character())
    out <- c(out, sprintf("There is no %s. The newest letter DHCS lists is %s.", u, label(newest$id)))
  if (identical(res$notice, "no_index") || identical(res$notice, "no_match")) return(if (length(out)) out)

  for (id in res$named %||% character()) {
    r <- L[L$id == id, , drop = FALSE]
    by <- idx$superseded_by[[id]]
    if (!is.null(res$as_of) && res$intent != "lineage") {
      # "Was APL 23-032 in effect in 2020?" is a question about that date,
      # not about today: answer it from the issue and replacement dates.
      when <- as_of_text(res$as_of)
      out <- c(out, if (!is.na(r$issued) && r$issued > format(res$as_of[2]))
        sprintf("%s was not in effect %s: it was issued %s.", id, when, long_date(r$issued))
      else if (!is.na(r$until) && r$until <= format(res$as_of[1]))
        sprintf("%s was not in effect %s: it was superseded by %s.", id, when, replaced_by(id))
      else sprintf("%s was in effect %s%s.", id, when,
        if (length(by)) sprintf(" (issued %s; later superseded by %s)", long_date(r$issued), replaced_by(id))
        else if (!is.na(r$issued)) sprintf(" (issued %s)", long_date(r$issued)) else ""))
      next
    }
    if (!isTRUE(r$in_index) && res$intent != "lineage") {
      # Listed by DHCS but not saved here: say what is known, and where to read it.
      out <- c(out, sprintf("%s is listed by DHCS but is not in this index yet, so its text cannot be searched here; open it on the DHCS site.", label(id)))
      if (length(by)) out <- c(out, sprintf("It was superseded by %s.", replaced_by(id)))
      next
    }
    if (res$intent == "lineage") {
      prev <- idx$supersedes[[id]]
      out <- c(out, if (length(prev)) sprintf("%s replaced %s.", id, paste(vapply(prev, label, ""), collapse = "; "))
                    else sprintf("No earlier letter is recorded as replaced by %s.", id))
    } else if (length(by)) {
      now <- successors_in_force(idx, id)
      out <- c(out, sprintf("%s is no longer in effect. It was superseded by %s.", id, replaced_by(id)))
      if (length(now) && !identical(sort(now), sort(by)))
        out <- c(out, sprintf("The letter in force now is %s.", paste(vapply(now, label, ""), collapse = "; ")))
    } else if (res$intent == "status" || just_number(res$question)) {
      out <- c(out, switch(r$status,
        retired = sprintf("%s is no longer in effect: DHCS lists it as retired, with no replacement named.", label(id)),
        unknown = sprintf("This installation cannot say whether %s is still in effect: its letter graph has not been built.", id),
        sprintf("%s is current: no later letter supersedes it.", label(id))))
    }
  }
  out <- c(out, res$programs$statements)
  if (!is.null(res$as_of) && !length(res$named) && !is.null(letters) && nrow(letters)) {
    top <- letters$id[1]
    r <- L[L$id == top, , drop = FALSE]
    out <- c(out, sprintf("Showing letters in force %s. Best match: %s%s.", as_of_text(res$as_of), label(top),
      if (!is.na(r$until)) sprintf(", in force until %s", long_date(r$until)) else ", still in force"))
  } else if (res$intent %in% c("lookup", "successor") && !length(res$named) && !length(res$programs$statements) &&
             !is.null(letters) && nrow(letters) && !isTRUE(res$low_match) && !length(res$absent)) {
    top <- letters$id[1]
    r <- L[L$id == top, , drop = FALSE]
    out <- c(out, sprintf("Best match: %s.%s", label(top), switch(r$status,
      current = " It is current.",
      retired = " DHCS lists it as retired.",
      superseded = sprintf(" It was superseded by %s.", paste(idx$superseded_by[[top]], collapse = " and ")),
      "")))
  }
  if (length(res$absent))
    out <- c(out, sprintf("The letters never mention %s, so they may not cover this. The closest letters are below.",
                          and_list(res$absent)))
  else if (isTRUE(res$low_match))
    out <- c(out, "No letter speaks to this directly. The closest passages are below; check them before relying on them.")
  if (length(out)) out
}

#' "A", "A and B", "A, B and C".
and_list <- function(x) if (length(x) <= 1) paste(x) else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])

#' A question that is only a letter number: "23-032", "APL 23-032?".
just_number <- function(q) grepl("(?i)^\\s*(apl\\s*)?[0-9]{2}\\s?-?\\s?[0-9]{1,3}\\s*\\??\\s*$", q, perl = TRUE)

#' Print a search result to the console.
print_search <- function(res) {
  cat("Q:", res$question, "\n")
  if (length(res$trace$changes)) cat("  understood as:", res$trace$normalized, "(", paste(res$trace$changes, collapse = "; "), ")\n")
  for (s in res$statement %||% character()) cat(" >", s, "\n")
  if (!is.null(res$excerpt)) cat(" \"", gsub("<[^>]+>", "", res$excerpt$html), "\" (", res$excerpt$id, ", page ", res$excerpt$page, ")\n", sep = "")
  if (!is.null(res$letters)) for (i in seq_len(nrow(res$letters))) {
    r <- res$letters[i, ]
    cat(sprintf("  %d. %s  %s  [%s%s]%s  p.%s\n", i, r$id, substr(r$title, 1, 70), r$status,
                if (nzchar(r$superseded_by)) paste(" by", r$superseded_by) else "",
                if (!is.na(r$because)) paste0("  (", r$because, ")") else "", r$page))
  }
  cat(sprintf("  %.0f ms\n", res$trace$total_ms %||% 0))
  invisible(res)
}
