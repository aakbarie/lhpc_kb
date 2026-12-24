# Ingest/retrieval configuration.
#
# Carried over from ../knowledge_base/policy_search/R/config.R, which is the
# measured reference implementation — chunk size, overlap, and the embedder
# resolution are its numbers, not new guesses. What is new here is that one
# store serves 18 corpora, so `plan_id` is a first-class column and the
# embedded text says which plan a chunk belongs to (see R/ingest.R).
#
# Paths come from kb_paths() in fetch_common.R so fetch and ingest cannot
# disagree about where the PDFs are.

env_chr <- function(key, default) {
  v <- Sys.getenv(key); if (nzchar(v)) v else default
}
env_num <- function(key, default) {
  v <- suppressWarnings(as.numeric(Sys.getenv(key))); if (is.na(v)) default else v
}
env_lgl <- function(key, default) {
  v <- tolower(trimws(Sys.getenv(key)))
  if (!nzchar(v)) return(default)
  v %in% c("1", "true", "yes", "on")
}

#' KEY=VALUE lines from .env at the project root. Already-set variables win,
#' so `KB_EMBED_PROVIDER=ollama Rscript ...` beats the file.
kb_load_dotenv <- function(path = file.path(kb_root(), ".env")) {
  if (!file.exists(path)) return(invisible(FALSE))
  lines <- trimws(readLines(path, warn = FALSE))
  for (line in lines[nzchar(lines) & !startsWith(lines, "#")]) {
    eq <- regexpr("=", line, fixed = TRUE)
    if (eq < 1) next
    key <- trimws(substr(line, 1, eq - 1))
    raw <- trimws(substr(line, eq + 1, nchar(line)))
    # A quoted value is taken as written; an unquoted one ends at " #", so
    # .env.example's inline notes do not become values.
    val <- if (grepl("^([\"']).*\\1$", raw)) substr(raw, 2, nchar(raw) - 1) else trimws(sub("(^|\\s+)#.*$", "", raw))
    if (nzchar(key) && !nzchar(Sys.getenv(key))) {
      args <- list(val); names(args) <- key
      do.call(Sys.setenv, args)
    }
  }
  invisible(TRUE)
}

kb_config <- function() {
  kb_load_dotenv()
  paths <- kb_paths()
  list(
    pdf_dir    = paths$pdf,
    # Where a letter opens when a reader selects it. "dhcs": DHCS's own copy,
    # framed beside the results, so a reader always sees the letter as DHCS
    # publishes it and the server need not keep the PDFs once the index is
    # built. "local": the copy in pdf_dir, for a server that cannot reach
    # dhcs.ca.gov or a browser that will not frame it. "auto" (the default):
    # local when this server has the PDFs, dhcs when it has none. See
    # kb_viewer().
    viewer     = env_chr("KB_VIEWER", "auto"),
    catalog    = paths$catalog,
    store_path = env_chr("KB_STORE", file.path(dirname(paths$catalog),
                                               "lhpc.ragnar.duckdb")),

    # --- chunking (policy_search's measured values) -------------------------
    chunk_size    = env_num("KB_CHUNK_SIZE", 1600),
    chunk_overlap = env_num("KB_CHUNK_OVERLAP", 0.5),
    # Prepend the document's identity to each chunk's embedded context.
    # Changing this requires a rebuild — see chunk_document() in R/ingest.R.
    context_prefix = env_lgl("KB_CONTEXT_PREFIX", TRUE),
    # Include the PLAN in that prefix. New here, and the reason is the failure
    # mode a multi-plan corpus introduces: 18 corpora describe the same
    # Medi-Cal obligations in near-identical language, so a chunk that says
    # only "UM01 Authorization Review" is indistinguishable from another
    # plan's. Off only to measure what it is worth.
    plan_in_context = env_lgl("KB_PLAN_IN_CONTEXT", TRUE),

    # --- generation (optional) ----------------------------------------------
    # Search never calls a language model. A model, if set, only writes a
    # short answer over passages search already found, so its quality is a
    # measure of the grounding rather than of model cleverness.
    # ollama | openai | anthropic | google | azure (see LLM_PROVIDERS below).
    # No model set means no server model; readers may still bring their own.
    chat_provider = env_chr("KB_CHAT_PROVIDER", "ollama"),
    # Empty means the server's model is off, whatever the provider.
    chat_model = env_chr("KB_CHAT_MODEL", ""),

    # --- embedding ----------------------------------------------------------
    # "ollama" (local, nothing leaves the machine) | "openai" | "azure".
    # The corpus is public documents, so a hosted embedder discloses nothing
    # about it — but the QUERY is embedded on every search, and a call-center
    # query can carry member details. Keep "ollama" if queries must stay
    # on-machine. Ingest and retrieval must use the SAME model: a store built
    # with 1536-dim OpenAI vectors cannot be searched with 768-dim nomic ones.
    # Search then skips the meaning lane and readiness names both lengths
    # (kb_embed_mismatch()); it used to fail the whole search.
    embed_provider  = env_chr("KB_EMBED_PROVIDER", "ollama"),
    embed_model     = env_chr("KB_EMBED_MODEL", ""),      # "" -> provider default
    embed_batch     = env_num("KB_EMBED_BATCH", 64),
    # A second embedding model, searched alongside the first (R/lanes.R).
    # "none" switches it off. Ollama only.
    embed_model_2   = env_chr("KB_EMBED_MODEL_2", "embeddinggemma-2:270m-nvfp4-text"),
    openai_base_url = env_chr("OPENAI_BASE_URL", "https://api.openai.com/v1"),
    ollama_base_url = env_chr("KB_OLLAMA_URL", "http://localhost:11434"),
    azure_endpoint     = env_chr("AZURE_OPENAI_ENDPOINT", ""),
    azure_api_version  = env_chr("AZURE_OPENAI_API_VERSION", "2024-10-21"),

    # --- learning from use (R/reviews.R) -------------------------------------
    # Keep each question asked, the letters it returned and how fast, the
    # letters opened, and what a reader says about the answer, so a change to
    # search can be measured on real questions (eval/reviewed). Off: nothing
    # is written and no verdict buttons show.
    # Hold each embedding lane's vectors in memory (about 70 MB per lane for
    # 12k passages), so the exact vector scan is a matrix product (~5 ms)
    # rather than a DuckDB scan (~19 ms). 0 on a host short of memory.
    vectors_in_memory = env_lgl("KB_VECTORS_IN_MEMORY", TRUE),
    reviews    = env_lgl("KB_REVIEWS", TRUE),
    review_dir = env_chr("KB_REVIEW_DIR", file.path(dirname(paths$catalog), "reviews"))
  )
}

# --- language models (optional) ---------------------------------------------
#
# Search never calls one. A model only writes a short answer over passages
# search found. Two ways to supply one:
#
#   * the server's model, set by whoever runs the app (KB_CHAT_PROVIDER,
#     KB_CHAT_MODEL and the provider's key in .env);
#   * the reader's own, chosen in the app: provider, model and their own
#     API key, held for that browser session only. Off when the operator
#     sets KB_ALLOW_OWN_MODEL=0.
#
# Either way it is one list, `llm`: provider, model, and for hosted
# providers key (empty = the provider's usual environment variable), plus
# endpoint and api_version for Azure.

LLM_PROVIDERS <- c(
  "Ollama (on this server)" = "ollama", "OpenAI" = "openai", "Anthropic" = "anthropic",
  "Google Gemini" = "google", "Microsoft Azure OpenAI" = "azure")

LLM_DEFAULT_MODEL <- c(ollama = "", openai = "gpt-4.1-mini", anthropic = "claude-haiku-5-5",
                       google = "gemini-2.5-flash", azure = "")

LLM_KEY_VAR <- c(openai = "OPENAI_API_KEY", anthropic = "ANTHROPIC_API_KEY",
                 google = "GEMINI_API_KEY", azure = "AZURE_OPENAI_API_KEY")

#' The server's model, from the environment.
server_llm <- function(cfg = kb_config()) {
  list(provider = cfg$chat_provider, model = cfg$chat_model, key = "",
       endpoint = cfg$azure_endpoint, api_version = cfg$azure_api_version, source = "server")
}

llm_key <- function(llm) {
  if (nzchar(llm$key %||% "")) return(llm$key)
  # Only the server's own model may use the operator's keys. A reader who
  # picks a provider and leaves the key blank must not run on them.
  if (!identical(llm$source %||% "server", "server")) return("")
  var <- LLM_KEY_VAR[[llm$provider]] %||% ""
  k <- if (nzchar(var)) Sys.getenv(var) else ""
  if (!nzchar(k) && identical(llm$provider, "google")) k <- Sys.getenv("GOOGLE_API_KEY")
  k
}

llm_label <- function(llm) {
  prov <- names(LLM_PROVIDERS)[match(llm$provider, LLM_PROVIDERS)] %||% llm$provider
  sprintf("%s, %s", sub(" \\(on this server\\)", "", prov), llm$model)
}

#' A chat object for an `llm` spec. Errors (no key, no model) are raised
#' here and caught by the caller, which degrades to search results alone.
kb_chat <- function(system_prompt, cfg = kb_config(), llm = server_llm(cfg)) {
  if (!nzchar(llm$model %||% "")) stop("no model is set", call. = FALSE)
  if (identical(llm$provider, "ollama")) {
    # Reasoning off by default. A local reasoning model otherwise writes
    # thousands of characters of scratch work before the answer: measured at
    # 56 s for one sentence with it, 3.5 s without. The answer is a summary
    # of passages already found, which needs no deliberation.
    effort <- Sys.getenv("KB_CHAT_REASONING", "none")
    return(ellmer::chat_ollama(system_prompt = system_prompt, model = llm$model,
                               base_url = cfg$ollama_base_url, echo = "none",
                               api_args = if (nzchar(effort)) list(reasoning_effort = effort) else list()))
  }
  key <- llm_key(llm)
  if (!nzchar(key)) stop("no API key for ", llm$provider, call. = FALSE)
  # The key is captured in a closure that ellmer calls when it sends the
  # request. It is not put in the environment or written anywhere.
  cred <- local({ k <- key; function() k })
  switch(llm$provider,
    openai = ellmer::chat_openai(system_prompt = system_prompt, model = llm$model,
                                 credentials = cred, echo = "none"),
    anthropic = ellmer::chat_anthropic(system_prompt = system_prompt, model = llm$model,
                                       credentials = cred, echo = "none"),
    google = ellmer::chat_google_gemini(system_prompt = system_prompt, model = llm$model,
                                        credentials = cred, echo = "none"),
    azure = {
      if (!nzchar(llm$endpoint %||% "")) stop("Azure OpenAI needs an endpoint", call. = FALSE)
      ellmer::chat_azure_openai(endpoint = llm$endpoint, model = llm$model,
                                api_version = llm$api_version %||% "2024-10-21",
                                system_prompt = system_prompt, credentials = cred, echo = "none")
    },
    stop("unknown provider: ", llm$provider, call. = FALSE))
}

#' The reply as plain text. Reasoning models prefix their answer with a
#' <think> block; that is the model's scratch work, not the answer, and it
#' would otherwise be shown to the reader as if it were.
kb_chat_text <- function(reply)
  trimws(gsub("(?s)<think>.*?</think>", "", as.character(reply), perl = TRUE))

#' Can this `llm` answer? Cheap: a key check for hosted providers, one local
#' HTTP call for Ollama. Hosted keys are not tested against the provider
#' here; a wrong key shows as an error on the first answer. Returns
#' list(ok, detail).
kb_chat_status <- function(cfg = kb_config(), llm = server_llm(cfg)) {
  reader <- !identical(llm$source %||% "server", "server")
  if (!nzchar(llm$model %||% ""))
    return(list(ok = FALSE, detail = if (reader) "Enter the name of a model." else "off: no model is set (KB_CHAT_MODEL)"))
  if (identical(llm$provider, "ollama")) {
    tags <- tryCatch(
      httr2::request(paste0(sub("/+$", "", cfg$ollama_base_url), "/api/tags")) |>
        httr2::req_timeout(3) |> httr2::req_perform() |> httr2::resp_body_json(),
      error = function(e) NULL)
    if (is.null(tags))
      return(list(ok = FALSE, detail = paste("Ollama is not answering at", cfg$ollama_base_url)))
    have <- vapply(tags$models, function(m) m$name %||% "", "")
    want <- llm$model
    # A reader picks from the list Answer settings shows; a name sent around
    # it is held to the same KB_OLLAMA_MODELS list.
    if (reader) have <- have[ollama_allowed(have)]
    if (!want %in% have && !paste0(want, ":latest") %in% have)
      return(list(ok = FALSE, detail = if (reader) sprintf("This server has no model called %s.", want)
                                       else sprintf("model %s is not pulled (ollama pull %s)", want, want)))
    # An embedding model is pulled too, but cannot write.
    caps <- tryCatch(
      httr2::request(paste0(sub("/+$", "", cfg$ollama_base_url), "/api/show")) |>
        httr2::req_body_json(list(model = want)) |> httr2::req_timeout(3) |>
        httr2::req_perform() |> httr2::resp_body_json(),
      error = function(e) NULL)$capabilities
    if (length(caps) && !"completion" %in% unlist(caps))
      return(list(ok = FALSE, detail = sprintf("%s cannot write answers (it is an embedding model).", want)))
    return(list(ok = TRUE, detail = sprintf("%s (local)", llm_label(llm))))
  }
  if (!llm$provider %in% LLM_PROVIDERS)
    return(list(ok = FALSE, detail = paste("unknown provider", llm$provider)))
  if (!nzchar(llm_key(llm)))
    return(list(ok = FALSE, detail = if (reader) sprintf("Enter your %s API key.", sub(",.*", "", llm_label(llm)))
                                     else sprintf("%s needs an API key (%s)", llm_label(llm), LLM_KEY_VAR[[llm$provider]])))
  if (identical(llm$provider, "azure") && !nzchar(llm$endpoint %||% ""))
    return(list(ok = FALSE, detail = if (reader) "Enter your Azure OpenAI endpoint."
                                     else "Azure OpenAI needs an endpoint (AZURE_OPENAI_ENDPOINT)"))
  if (identical(llm$provider, "azure") && reader && !azure_endpoint_ok(llm$endpoint))
    return(list(ok = FALSE, detail = "The endpoint must be an Azure OpenAI address, such as https://<resource>.openai.azure.com."))
  list(ok = TRUE, detail = llm_label(llm))
}

#' The models this server's Ollama has that can write answers, for the
#' reader to choose from. Embedding models and other models without the
#' "completion" capability are left out; so is anything KB_OLLAMA_MODELS
#' (comma-separated names or name prefixes, optional) does not list. Asked
#' at most once a minute. Returns list(ok, url, models = data.frame(name,
#' label)), or ok = FALSE with a detail when Ollama is not answering.
#' Whether each Ollama model name is on the KB_OLLAMA_MODELS list (names or
#' name prefixes, comma-separated). No list: every model is.
ollama_allowed <- function(names) {
  allow <- trimws(strsplit(Sys.getenv("KB_OLLAMA_MODELS"), ",")[[1]])
  allow <- allow[nzchar(allow)]
  if (!length(allow)) return(rep(TRUE, length(names)))
  vapply(names, function(n) any(startsWith(n, allow)), TRUE, USE.NAMES = FALSE)
}

ollama_models <- function(cfg = kb_config(), refresh = FALSE) {
  if (!refresh && !is.null(.ollama_cache$at) && difftime(Sys.time(), .ollama_cache$at, units = "secs") < 60 &&
      identical(.ollama_cache$url, cfg$ollama_base_url)) return(.ollama_cache$value)
  base <- sub("/+$", "", cfg$ollama_base_url)
  call <- function(path, body = NULL) tryCatch({
    r <- httr2::request(paste0(base, path)) |> httr2::req_timeout(3)
    if (!is.null(body)) r <- httr2::req_body_json(r, body)
    httr2::resp_body_json(httr2::req_perform(r))
  }, error = function(e) NULL)
  tags <- call("/api/tags")
  value <- if (is.null(tags)) {
    list(ok = FALSE, url = base, models = data.frame(name = character(), label = character()),
         detail = sprintf("Ollama is not answering at %s.", base))
  } else {
    names <- vapply(tags$models, function(m) m$name %||% "", "")
    names <- names[ollama_allowed(names)]
    rows <- lapply(names, function(n) {
      info <- call("/api/show", list(model = n))
      caps <- unlist(info$capabilities)
      if (is.null(info) || !"completion" %in% caps) return(NULL)
      size <- info$details$parameter_size %||% ""
      if (!nzchar(size) && is.numeric(info$model_info[["general.parameter_count"]]))
        size <- sprintf("%.1fB", info$model_info[["general.parameter_count"]] / 1e9)
      data.frame(name = n, label = if (nzchar(size)) sprintf("%s (%s)", sub(":latest$", "", n), size) else sub(":latest$", "", n))
    })
    m <- do.call(rbind, rows) %||% data.frame(name = character(), label = character())
    list(ok = TRUE, url = base, models = m,
         detail = if (nrow(m)) sprintf("%d model%s on the Ollama server at %s.", nrow(m), if (nrow(m) == 1) "" else "s", base)
                  else sprintf("The Ollama server at %s has no model that can write answers. Pull one, for example: ollama pull qwen3:4b", base))
  }
  .ollama_cache$at <- Sys.time(); .ollama_cache$url <- cfg$ollama_base_url; .ollama_cache$value <- value
  value
}
.ollama_cache <- new.env()

#' A reader's Azure endpoint: https, on an Azure OpenAI host. The server
#' calls it, so an address inside the operator's network must not pass.
#' KB_AZURE_HOSTS adds host suffixes (comma-separated) for other clouds.
azure_endpoint_ok <- function(url) {
  u <- tryCatch(httr2::url_parse(trimws(url)), error = function(e) NULL)
  if (is.null(u) || !identical(u$scheme, "https") || !nzchar(u$hostname %||% "") || !is.null(u$port)) return(FALSE)
  allowed <- c(".openai.azure.com", ".cognitiveservices.azure.com", ".services.ai.azure.com",
               trimws(strsplit(Sys.getenv("KB_AZURE_HOSTS"), ",")[[1]]))
  allowed <- allowed[nzchar(allowed)]
  any(endsWith(tolower(u$hostname), tolower(allowed)))
}

#' May readers bring their own model? On unless the operator says not.
own_model_allowed <- function() !tolower(trimws(Sys.getenv("KB_ALLOW_OWN_MODEL", "1"))) %in% c("0", "false", "no", "off")

# Embedder resolution, carried over unchanged. The returned function bakes its
# settings in as literals rather than capturing them: ragnar persists the
# embedding function inside the store and re-evaluates it on connect WITHOUT
# its original environment, so a closure referring to `cfg` fails later with
# "object 'cfg' not found" — during ingest, long after the store was created.
kb_embed_azure <- function(endpoint, deployment, api_version, batch) {
  eval(bquote(function(x) {
    ep <- .(endpoint); dep <- .(deployment); ver <- .(api_version); bs <- .(batch)
    key <- Sys.getenv("AZURE_OPENAI_API_KEY")
    if (!nzchar(key)) stop("AZURE_OPENAI_API_KEY is not set.", call. = FALSE)
    url <- sprintf("%s/openai/deployments/%s/embeddings?api-version=%s",
                   sub("/+$", "", ep), dep, ver)
    out <- vector("list", 0L)
    for (i in seq(1L, length(x), by = bs)) {
      chunk <- x[i:min(i + bs - 1L, length(x))]
      resp <- httr2::request(url) |>
        httr2::req_headers(`api-key` = key) |>
        httr2::req_body_json(list(input = as.list(chunk))) |>
        httr2::req_timeout(120) |> httr2::req_retry(max_tries = 3) |>
        httr2::req_perform() |> httr2::resp_body_json()
      out <- c(out, lapply(resp$data, function(d) as.numeric(d$embedding)))
    }
    matrix(unlist(out), nrow = length(out), byrow = TRUE)
  }))
}

#' Embeddings through OpenAI, with rate limits treated as normal weather.
#'
#' `ragnar::embed_openai()` does not retry a 429, and a corpus this size will
#' certainly earn one: a full build died at document 700 of 2,447 after
#' 38,573 chunks, losing two hours of work to a single rejected request.
#' So this is the same small POST as the Azure path, with httr2 retrying on
#' 429 and 5xx and honouring `Retry-After` when the server sends it.
#'
#' A 429 is not always worth waiting for. OpenAI also sends it when the
#' account has no credits (`insufficient_quota`), and no retry fixes that, so
#' that one fails at once, with OpenAI's own message in the error. Search
#' passes `tries = 1` and a short timeout: a reader should not wait out a
#' backoff, and search runs on words alone meanwhile.
#'
#' Literal-baked for the same reason as the others — ragnar persists the
#' embedder inside the store and re-evaluates it on connect without its
#' original environment. So the helpers live inside the closure.
kb_embed_openai <- function(base_url, model, batch, tries = 8L, timeout = 180) {
  eval(bquote(function(x) {
    url <- paste0(sub("/+$", "", .(base_url)), "/embeddings")
    mdl <- .(model); bs <- .(batch)
    key <- Sys.getenv("OPENAI_API_KEY")
    if (!nzchar(key)) stop("OPENAI_API_KEY is not set.", call. = FALSE)
    # OpenAI's error object, list(type, code, message), or NULL.
    oai_error <- function(r) tryCatch(httr2::resp_body_json(r)$error, error = function(e) NULL)
    out <- vector("list", 0L)
    for (i in seq(1L, length(x), by = bs)) {
      chunk <- x[i:min(i + bs - 1L, length(x))]
      resp <- httr2::request(url) |>
        httr2::req_auth_bearer_token(key) |>
        httr2::req_body_json(list(input = as.list(chunk), model = mdl)) |>
        httr2::req_timeout(.(timeout)) |>
        httr2::req_retry(
          max_tries = .(tries),
          is_transient = function(r) {
            if (!httr2::resp_status(r) %in% c(429, 500, 502, 503, 529)) return(FALSE)
            e <- oai_error(r)
            !any(c(e$type, e$code) %in% c("insufficient_quota", "credit_balance_exhausted"))
          },
          # Retry-After is optional, and a 429 often omits it: then NA, and
          # httr2 backs off on its own. (Not NULL: httr2 >= 1.1 refuses it.)
          after = function(r) {
            ra <- suppressWarnings(as.numeric(httr2::resp_header(r, "retry-after", default = NA)))
            if (length(ra) == 1L && !is.na(ra)) ra else NA_real_
          }) |>
        httr2::req_error(body = function(r) {
          e <- oai_error(r)
          if (is.null(e$message)) return(NULL)
          paste(c(if (!is.null(e$code)) e$code else e$type, e$message), collapse = ": ")
        }) |>
        httr2::req_perform() |>
        httr2::resp_body_json()
      out <- c(out, lapply(resp$data, function(d) as.numeric(d$embedding)))
    }
    matrix(unlist(out), nrow = length(out), byrow = TRUE)
  }))
}

kb_embedder <- function(cfg = kb_config(), tries = 8L, timeout = 180) {
  batch <- as.integer(cfg$embed_batch)

  if (identical(cfg$embed_provider, "azure")) {
    model <- if (nzchar(cfg$embed_model)) cfg$embed_model else "text-embedding-3-large"
    return(kb_embed_azure(cfg$azure_endpoint, model, cfg$azure_api_version, batch))
  }
  if (identical(cfg$embed_provider, "openai")) {
    if (!nzchar(Sys.getenv("OPENAI_API_KEY")))
      stop("KB_EMBED_PROVIDER=openai but OPENAI_API_KEY is not set. ",
           "Add it to .env, or set KB_EMBED_PROVIDER=ollama.", call. = FALSE)
    model <- if (nzchar(cfg$embed_model)) cfg$embed_model else "text-embedding-3-small"
    return(kb_embed_openai(cfg$openai_base_url, model, batch, tries, timeout))
  }
  model <- if (nzchar(cfg$embed_model)) cfg$embed_model else "nomic-embed-text"
  eval(bquote(function(x) ragnar::embed_ollama(
    x, model = .(model), base_url = .(cfg$ollama_base_url), batch_size = .(batch))))
}

#' The configured embedding model, as an operator would name it.
kb_embed_label <- function(cfg = kb_config()) {
  default <- switch(cfg$embed_provider, openai = "text-embedding-3-small",
                    azure = "text-embedding-3-large", "nomic-embed-text")
  sprintf("%s %s", cfg$embed_provider, if (nzchar(cfg$embed_model)) cfg$embed_model else default)
}

#' Why an embedding call failed, in words an operator can act on.
#' reason is "no_credits" or "failed"; detail is the provider's own message.
kb_embed_failure <- function(e, cfg = kb_config()) {
  detail <- trimws(gsub("\\s+", " ", conditionMessage(e)))
  if (grepl("insufficient_quota|credit_balance_exhausted", detail))
    return(list(reason = "no_credits", detail = detail,
                fix = "Add credits to the OpenAI account (https://platform.openai.com/settings/organization/billing). Search works on words alone until then."))
  list(reason = "failed", detail = detail,
       fix = sprintf("Check KB_EMBED_PROVIDER, KB_EMBED_MODEL and the API key in .env (now: %s).", kb_embed_label(cfg)))
}

#' Embed one fixed phrase, the way search does. Reachable is not the same as
#' working: a key with no credits behind it passes every other check.
kb_embed_probe <- function(cfg = kb_config()) {
  v <- tryCatch(kb_embedder(cfg, tries = 1L, timeout = 8)("readiness check"), error = function(e) e)
  if (inherits(v, "error")) return(c(list(ok = FALSE, dim = NA_integer_), kb_embed_failure(v, cfg)))
  list(ok = TRUE, dim = ncol(v))
}

#' How long the index's vectors are (1536 for text-embedding-3-small, 768 for
#' nomic-embed-text), from the column type DuckDB reports, "FLOAT[1536]".
#' Questions must be embedded at the same length, or the meaning lane fails.
KB_EMBED_DIM_SQL <- "SELECT data_type FROM information_schema.columns
                      WHERE table_name = 'chunks' AND column_name = 'embedding'"
kb_embed_dim_of <- function(type) {
  n <- suppressWarnings(as.integer(sub("^FLOAT\\[([0-9]+)\\]$", "\\1", type[1])))
  if (length(n) == 1L && !is.na(n)) n else NA_integer_
}

#' NULL when a question vector fits the index; otherwise the problem, worded
#' for the operator. An unknown index length is not called a mismatch.
kb_embed_mismatch <- function(index_dim, query_dim, cfg = kb_config()) {
  if (is.na(index_dim) || identical(as.integer(query_dim), as.integer(index_dim))) return(NULL)
  list(reason = "size_mismatch",
       detail = sprintf("%s gives %d-number vectors, but the index was built with %d-number vectors",
                        kb_embed_label(cfg), as.integer(query_dim), as.integer(index_dim)),
       fix = "Set KB_EMBED_PROVIDER and KB_EMBED_MODEL in .env to the model the index was built with, or rebuild the index with the model now set.")
}

#' Where letters open: "local" (this server's copies) or "dhcs" (DHCS's own,
#' framed beside the results). KB_VIEWER=auto, the default, picks local when
#' this server has the letters' PDFs. A frame on the page's own address loads
#' anywhere; an app that embeds the page (a desktop app's side pane) may
#' refuse to frame another site and send it to the system browser instead,
#' one tab per attempt. Decided for the server, not per letter: a letter with
#' no copy says so rather than falling back to DHCS's frame.
kb_viewer <- function(cfg = kb_config()) {
  v <- tolower(trimws(cfg$viewer %||% "auto"))
  if (v %in% c("local", "dhcs")) return(v)
  pdfs <- list.files(file.path(cfg$pdf_dir, "dhcs_apl"), pattern = "\\.pdf$", ignore.case = TRUE)
  if (length(pdfs)) "local" else "dhcs"
}
