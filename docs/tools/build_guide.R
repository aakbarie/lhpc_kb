# Build the printable User Guide from docs/USER_GUIDE.md.
#
#   Rscript docs/tools/build_guide.R
#
# Writes docs/USER_GUIDE.html: one self-contained page (figures embedded)
# set for reading and for print. Body text is a book serif at 11 pt with
# 1.5 leading and a 36-em measure; headings, tables, callouts and captions
# are in a sans-serif; commands are monospace. Print it from a browser to
# get a PDF: each chapter starts a page, and figures never split.
#
# Needs only the commonmark package, which Shiny already installs.

root <- normalizePath(".")
src <- file.path(root, "docs", "USER_GUIDE.md")
if (!file.exists(src)) stop("run from the project folder")
out <- file.path(root, "docs", "USER_GUIDE.html")

md <- paste(readLines(src, encoding = "UTF-8"), collapse = "\n")
body <- commonmark::markdown_html(md, extensions = TRUE, smart = TRUE)

# Embed the figures, so the page can be mailed or archived as one file.
embed <- function(html) {
  m <- gregexpr('src="images/[^"]+\\.png"', html)[[1]]
  if (m[1] < 0) return(html)
  for (tag in unique(regmatches(html, list(m))[[1]])) {
    f <- file.path(root, "docs", sub('^src="(.*)"$', "\\1", tag))
    if (!file.exists(f)) next
    uri <- paste0('src="data:image/png;base64,', jsonlite::base64_enc(readBin(f, "raw", file.size(f))), '"')
    html <- gsub(tag, uri, html, fixed = TRUE)
  }
  html
}
body <- embed(body)
# A figure's caption is the bold line right after it; keep the two together.
body <- gsub('<p>(<img [^>]+>)</p>\\s*<p><strong>(Figure [^<]+)</strong></p>',
             '<figure>\\1<figcaption>\\2</figcaption></figure>', body, perl = TRUE)

css <- '
@page { size: letter; margin: 0.9in 0.85in 1in; }
:root { --ink: #1b1f24; --soft: #5b6470; --rule: #c9ced6; --accent: #1f5f8b; }
html { font-size: 11pt; }
body {
  font-family: "Iowan Old Style", "Charter", "Bitstream Charter", "Sitka Text", Cambria, Georgia, serif;
  line-height: 1.5; color: var(--ink); max-width: 36em; margin: 3rem auto; padding: 0 1.5rem;
  font-variant-numeric: oldstyle-nums; hyphens: auto; text-rendering: optimizeLegibility;
}
h1, h2, h3, table, figcaption, .note {
  font-family: -apple-system, "Segoe UI", "Helvetica Neue", Arial, sans-serif;
  font-variant-numeric: lining-nums tabular-nums;
}
h1 { font-size: 2.1rem; line-height: 1.15; margin: 0 0 .25rem; letter-spacing: -.01em; }
h1 + p { color: var(--soft); margin-top: 0; }
h2 { font-size: 1.35rem; margin: 2.6rem 0 .6rem; padding-bottom: .25rem; border-bottom: 1.5px solid var(--ink); }
h3 { font-size: 1.05rem; margin: 1.8rem 0 .4rem; }
p, li { orphans: 3; widows: 3; }
hr { border: 0; border-top: 1px solid var(--rule); margin: 2rem 0; }
a { color: var(--accent); }
code { font-family: "SF Mono", Menlo, Consolas, "Liberation Mono", monospace; font-size: .86em;
       background: #f2f4f7; padding: .05em .3em; border-radius: 3px; }
pre { background: #f2f4f7; padding: .7rem .9rem; border-radius: 4px; overflow-x: auto; }
pre code { background: none; padding: 0; }
table { border-collapse: collapse; width: 100%; font-size: .86rem; line-height: 1.4; margin: .8rem 0 1.4rem; }
th, td { text-align: left; vertical-align: top; padding: .35rem .6rem .35rem 0; border-bottom: 1px solid var(--rule); }
th { border-bottom: 1.5px solid var(--ink); font-weight: 600; }
td:first-child { white-space: nowrap; }
figure { margin: 1.4rem 0 .4rem; break-inside: avoid; }
figure img { width: 100%; border: 1px solid var(--rule); }
figcaption { font-size: .82rem; font-weight: 600; margin-top: .4rem; }
figure + table { margin-top: .2rem; }
em:first-child { font-style: normal; font-weight: 600; }
@media screen and (min-width: 70em) { body { max-width: 44em; } }
@media print {
  body { margin: 0; max-width: none; padding: 0; }
  h2 { break-before: page; }
  h2:first-of-type { break-before: avoid; }
  h2, h3 { break-after: avoid; }
  table, pre { break-inside: avoid; }
  a { color: inherit; text-decoration: none; }
}
'

page <- paste0('<!DOCTYPE html>\n<html lang="en"><head><meta charset="utf-8">\n',
               '<meta name="viewport" content="width=device-width, initial-scale=1">\n',
               '<title>APL Search User Guide</title>\n<style>', css, '</style></head>\n<body>\n',
               body, '\n</body></html>\n')
writeLines(page, out, useBytes = TRUE)
message("wrote docs/USER_GUIDE.html (", round(file.size(out) / 1e6, 1), " MB)")
