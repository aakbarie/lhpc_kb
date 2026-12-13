# Capture the User Guide's figures from the running app.
#
#   Rscript docs/tools/capture_screenshots.R
#
# Starts APL Search in the background, drives it with headless Chrome
# (chromote), and writes PNGs to docs/images/. Re-run after any change to
# the interface, so the guide never shows a screen the software no longer
# has.
#
# Two installations are photographed:
#
#   * "full": this checkout's data/ (letters, index, graph). If
#     KB_SHOT_MODEL names an Ollama model (default apl-gemma4) and Ollama
#     has it, the written-answer figure is taken too; otherwise skipped.
#   * "fresh": an empty data folder, which is what someone who has just
#     cloned the repository sees.
#
# Numbered callouts are drawn into the page before each capture and removed
# after, so a figure and its legend in the guide always agree on what
# marker 3 points at.

suppressPackageStartupMessages({ library(chromote); library(processx) })

root <- normalizePath(".")
if (!file.exists(file.path(root, "run.R"))) stop("run from the project folder")
out_dir <- file.path(root, "docs", "images")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

W <- 1360; H <- 860; SCALE <- 2          # CSS pixels; PNGs are 2720 x 1720
MODEL <- Sys.getenv("KB_SHOT_MODEL", "apl-gemma4")
`%||%` <- function(a, b) if (is.null(a)) b else a

# --- app process ---------------------------------------------------------------

start_app <- function(port, env = character()) {
  p <- process$new("Rscript", c("run.R", port),
                   env = c("current", KB_NO_BROWSER = "1", env),
                   stdout = "|", stderr = "2>&1", wd = root)
  url <- sprintf("http://127.0.0.1:%d/", port)
  for (i in 1:90) {
    ok <- tryCatch({ readLines(url, warn = FALSE, n = 1); TRUE }, error = function(e) FALSE)
    if (ok) return(list(proc = p, url = url))
    Sys.sleep(1)
  }
  cat(p$read_all_output()); stop("the app did not start on port ", port)
}

# --- browser helpers -------------------------------------------------------------

b <- ChromoteSession$new(width = W, height = H)
b$Emulation$setDeviceMetricsOverride(width = W, height = H,
                                     deviceScaleFactor = SCALE, mobile = FALSE)

js <- function(code) b$Runtime$evaluate(code, awaitPromise = TRUE, returnByValue = TRUE)$result$value
json <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE)

#' Wait until Shiny has been idle for `settle` seconds.
idle <- function(timeout = 120, settle = 0.8) {
  t0 <- Sys.time(); quiet_since <- NULL
  repeat {
    busy <- isTRUE(js("document.documentElement.classList.contains('shiny-busy') ||
                       !window.Shiny || !Shiny.shinyapp || !Shiny.shinyapp.isConnected()"))
    if (busy) quiet_since <- NULL
    else if (is.null(quiet_since)) quiet_since <- Sys.time()
    else if (difftime(Sys.time(), quiet_since, units = "secs") > settle) return(invisible())
    if (difftime(Sys.time(), t0, units = "secs") > timeout) stop("Shiny did not settle")
    Sys.sleep(0.2)
  }
}

# A letter loads from DHCS: wait for its frame (up to 30 s), then for the
# PDF viewer to draw the page.
wait_letter <- function() {
  for (i in 1:60) { if (isTRUE(js("!!document.querySelector('.viewer-card.loaded')"))) break; Sys.sleep(0.5) }
  Sys.sleep(2.5)
}
go <- function(url) { b$Page$navigate(url); Sys.sleep(1.5); idle() }
search <- function(base, q) go(paste0(base, "?q=", utils::URLencode(q, reserved = TRUE)))

#' Click the first element matching `selector` (and containing `text`, if given).
click <- function(selector, text = NULL) {
  js(sprintf("(function(){var e=[].slice.call(document.querySelectorAll(%s));
     if(%s) e=e.filter(function(x){return x.textContent.indexOf(%s)>=0});
     if(e[0]) e[0].click(); return !!e[0];})()",
     json(selector), if (is.null(text)) "false" else "true", json(text %||% "")))
  Sys.sleep(0.8); idle()
}

#' Numbered callouts: each item is list(sel, n, side, text?) and places a
#' marker just outside that side of the first matching element.
callouts <- function(items) {
  js(sprintf("(function(items){
    items.forEach(function(it){
      var els=[].slice.call(document.querySelectorAll(it.sel));
      if(it.text) els=els.filter(function(e){return e.textContent.indexOf(it.text)>=0});
      var e=els[0]; if(!e) return;
      var r=e.getBoundingClientRect(), d=document.createElement('div');
      d.className='doc-callout'; d.textContent=it.n;
      var x=r.left-30, y=r.top+r.height/2-12;
      if(it.side==='right'){x=r.right+6;} if(it.side==='top'){x=r.left+r.width/2-12;y=r.top-30;}
      if(it.side==='bottom'){x=r.left+r.width/2-12;y=r.bottom+6;}
      if(it.side==='inside'){x=r.left+6;y=r.top+6;}
      x=Math.max(4,Math.min(x,window.innerWidth-28)); y=Math.max(4,Math.min(y,window.innerHeight-28));
      d.style.cssText='position:fixed;z-index:99999;left:'+x+'px;top:'+y+'px;width:24px;height:24px;'+
        'border-radius:50%%;background:#c0392b;color:#fff;font:700 13px/24px Helvetica,Arial,sans-serif;'+
        'text-align:center;box-shadow:0 0 0 2px #fff,0 1px 4px rgba(0,0,0,.35);';
      document.body.appendChild(d);
    });})(%s)", json(items)))
}
clear_callouts <- function() js("document.querySelectorAll('.doc-callout').forEach(function(e){e.remove()})")

shot <- function(name, marks = NULL) {
  if (!is.null(marks)) callouts(marks)
  Sys.sleep(0.3)
  img <- b$Page$captureScreenshot(format = "png")
  writeBin(jsonlite::base64_dec(img$data), file.path(out_dir, paste0(name, ".png")))
  clear_callouts()
  message("  wrote docs/images/", name, ".png")
}

have_model <- function(model) {
  tags <- tryCatch(jsonlite::fromJSON("http://localhost:11434/api/tags")$models$name,
                   error = function(e) character())
  any(sub(":latest$", "", tags) == sub(":latest$", "", model))
}

# --- the full installation -------------------------------------------------------

message("APL Search (full installation)")
with_model <- have_model(MODEL)
app <- start_app(8181, if (with_model) c(KB_CHAT_PROVIDER = "ollama", KB_CHAT_MODEL = MODEL)
                       else c(KB_CHAT_MODEL = ""))

go(app$url)
shot("fig-2-1-start", list(
  list(sel = "#q", n = 1, side = "left"),
  list(sel = ".examples", n = 2, side = "left"),
  list(sel = ".corpus-line", n = 3, side = "bottom"),
  list(sel = ".masthead-side a", text = "Status", n = 4, side = "bottom")))

search(app$url, "Is APL 21-012 still in effect?")
shot("fig-3-1-status-answer", list(
  list(sel = ".statement", n = 1, side = "left"),
  list(sel = ".excerpt", n = 2, side = "left"),
  list(sel = ".badge-current", n = 3, side = "right"),
  list(sel = ".badge-old", n = 4, side = "right"),
  list(sel = ".pages", n = 5, side = "left")))

# The README's opening figure: the same answer with its letter open beside
# it, and no callouts.
click(".excerpt a.apl-open")
wait_letter()
shot("hero")
click(".viewer-card .btn-close")

search(app$url, "prior auth timeframes for urgent requests")
shot("fig-3-2-content-answer", list(
  list(sel = ".excerpt mark", n = 1, side = "top"),
  list(sel = ".result-meta", n = 2, side = "right"),
  list(sel = ".snippet", n = 3, side = "left")))

click(".excerpt a.apl-open")
wait_letter()
shot("fig-3-3-viewer", list(
  list(sel = ".viewer-title", n = 1, side = "left"),
  list(sel = ".viewer-actions a", n = 2, side = "top"),
  list(sel = ".viewer-frame", n = 3, side = "inside")))
click(".viewer-card .btn-close")

search(app$url, "In 2019, which APL set threshold language standards?")
shot("fig-3-4-as-of", list(list(sel = ".statement", n = 1, side = "left")))

search(app$url, "What does APL 26-099 require?")
shot("fig-3-5-unknown-letter", list(list(sel = ".statement", n = 1, side = "left")))

go(app$url)
click(".masthead-side a", "Answer settings")
js("$('input[name=llm_mode][value=own]').prop('checked',true).trigger('change'); 0"); Sys.sleep(0.8)
shot("fig-4-1-answer-settings", list(
  list(sel = "#llm_mode", n = 1, side = "left"),
  list(sel = ".own-model .selectize-control", n = 2, side = "left"),
  list(sel = "#llm_key", n = 3, side = "left"),
  list(sel = ".own-model p", n = 4, side = "left")))
js("$('.modal').modal('hide'); 0"); Sys.sleep(0.8)

if (with_model) {
  search(app$url, "Who qualifies for Enhanced Care Management?")
  # Answers are written in the background, so Shiny is idle while one is
  # being written: wait for the answer itself.
  click("#ask")
  for (i in 1:600) { if (isTRUE(js("!!document.querySelector('.answer-text, .alert-secondary')"))) break; Sys.sleep(0.5) }
  idle()
  shot("fig-4-2-written-answer", list(
    list(sel = ".llm-badge", n = 1, side = "bottom"),
    list(sel = ".answer-text", n = 2, side = "left"),
    list(sel = ".answer-foot", n = 3, side = "left")))
} else message("  skipped fig-4-2: Ollama has no ", MODEL)

click(".masthead-side a", "Status")
shot("fig-5-1-status")
app$proc$kill()

# --- the fresh installation ------------------------------------------------------

fresh <- tempfile("fresh-data-"); dir.create(fresh)
message("APL Search (fresh clone)")
app <- start_app(8182, c(LHPC_DATA_DIR = fresh, KB_CHAT_MODEL = "", KB_APL_MIRROR = ""))
search(app$url, "doula services")
shot("fig-2-2-fresh", list(
  list(sel = ".alert-warning", n = 1, side = "left"),
  list(sel = ".alert-secondary, .empty", n = 2, side = "left")))
click(".alert-warning a", "Details")
shot("fig-2-3-fresh-status")
app$proc$kill()

b$close()
message("done: ", length(list.files(out_dir, "\\.png$")), " figures in docs/images/")
