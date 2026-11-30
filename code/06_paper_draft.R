# =============================================================================
# 06_paper_draft.R
# Assembles the paper draft: the section texts in paper/*.md (in file-name order)
# with tables and figures from 05_paper_tables.R put where the text has a line
# "[[표 n]]" or "[[그림 n]]". TeX math in $...$ / $$...$$ is rendered by KaTeX
# (loaded from cdn.jsdelivr.net, so building the PDF needs a network connection). Output: reports/본문_초안.pdf.
# Run from "Final Project":  Rscript code/06_paper_draft.R
# Not part of the submission file.
# =============================================================================
library(commonmark)
E <- new.env()
sys.source("code/05_paper_tables.R", envir = E)       # builds T1-T8, TD, TM, TG, F1-F3, FD, FM, appendix tables (and refreshes the table preview)
OUT_HTML <- "output/report/paper_draft.html"
OUT_PDF  <- "reports/본문_초안.pdf"

# design v9 layout: main text = baseline, US share and decomposition (v8), persistence and variance channel (v9);
# appendix A3 = model diagnostics; appendix B = the first question (v6-v7), one table (11-29 trim). Tables built under older numbers get their caption number replaced.
relabel <- function(b, k, from = NULL, to = NULL) {
  b <- sub("<figcaption>(표|그림) [^.]+\\.", paste0("<figcaption>", k, "."), b)
  if (!is.null(from)) for (i in seq_along(from)) b <- gsub(from[i], to[i], b, fixed = TRUE)
  b }
blocks <- c("표 1" = E$T1, "표 2" = E$T2, "표 3" = E$TD, "표 4" = E$TM, "표 5" = E$TG,
            "그림 1" = E$F1, "그림 2" = E$F2, "그림 3" = E$FD, "그림 4" = E$FM,
            "표 A1" = E$TA1, "표 A2" = relabel(E$TA6, "표 A2"), "표 A3" = E$TDX,
            "표 B1" = relabel(E$T3, "표 B1", "식 (4)", "식 (B1)"))
blocks <- gsub("<br><span class='src'>.*?</span>", "", blocks, perl = TRUE)   # source-file lines are for the table preview only
# subscripts in table labels and notes (the text uses KaTeX; tables keep plain HTML)
for (p in list(c("σ²_s", "σ<sup>2</sup><sub>s</sub>"), c("σ²_e", "σ<sup>2</sup><sub>e</sub>"), c("C_s", "C<sub>s</sub>"),
               c("C_β", "C<sub>β</sub>"), c("C_e", "C<sub>e</sub>"), c("σ_s", "σ<sub>s</sub>"), c("σ_e", "σ<sub>e</sub>"),
               c("h_s", "h<sub>s</sub>"), c("h_e", "h<sub>e</sub>"), c("β_연도", "β<sub>연도</sub>")))
  blocks <- gsub(p[1], p[2], blocks, fixed = TRUE)
files <- sort(list.files("paper", pattern = "\\.md$", full.names = TRUE))
stopifnot(length(files) > 0)
md_text <- function(f) gsub("(?s)<!--.*?-->", "", paste(readLines(f, encoding = "UTF-8"), collapse = "\n"), perl = TRUE)  # drop editor notes
# Math: $$...$$ (display, own paragraph) and $...$ (inline) are TeX. They are swapped out before the
# markdown step (so _ and \ survive) and put back as spans that KaTeX renders in the browser.
MATH <- character(0); MATHD <- logical(0)
protect <- function(x) {
  for (pat in c("(?s)\\$\\$(.+?)\\$\\$", "\\$([^$\n]+?)\\$")) {
    disp <- startsWith(pat, "(?s)")
    m <- gregexpr(pat, x, perl = TRUE); hits <- regmatches(x, m)[[1]]
    if (length(hits)) {
      tok <- paste0("@@MATH", length(MATH) + seq_along(hits), "@@")
      MATH <<- c(MATH, sub(pat, "\\1", hits, perl = TRUE)); MATHD <<- c(MATHD, rep(disp, length(hits)))
      regmatches(x, m) <- list(tok)
    }
  }
  if (grepl("$", x, fixed = TRUE)) stop("unpaired $ in paper text")
  x
}
esc <- function(t) gsub(">", "&gt;", gsub("<", "&lt;", gsub("&", "&amp;", t, fixed = TRUE), fixed = TRUE), fixed = TRUE)
body <- paste(sapply(files, function(f) markdown_html(protect(md_text(f)), extensions = TRUE, smart = FALSE)), collapse = "\n")
for (i in rev(seq_along(MATH))) {
  tok <- paste0("@@MATH", i, "@@")
  if (MATHD[i]) body <- sub(paste0("<p>", tok, "</p>"), paste0("<div class='math' data-display='1'>", esc(MATH[i]), "</div>"), body, fixed = TRUE)
  else body <- sub(tok, paste0("<span class='math' data-display='0'>", esc(MATH[i]), "</span>"), body, fixed = TRUE)
}
if (grepl("@@MATH", body, fixed = TRUE)) stop("display math must stand alone in its paragraph")
# journal layout: reference list without bullets (hanging indent), appendix from a new page
stopifnot(grepl("<h2>참고문헌</h2>\n<ul>", body, fixed = TRUE), grepl("<h2>부록</h2>", body, fixed = TRUE))
body <- sub("<h2>참고문헌</h2>\n<ul>", "<h2>참고문헌</h2>\n<ul class='refs'>", body, fixed = TRUE)
body <- sub("<h2>부록</h2>", "<h2 class='appendix'>부록</h2>", body, fixed = TRUE)
used <- character(0)
for (k in names(blocks)) {
  tag <- paste0("<p>[[", k, "]]</p>")
  if (grepl(tag, body, fixed = TRUE)) { body <- gsub(tag, blocks[[k]], body, fixed = TRUE); used <- c(used, k) }
}
left <- regmatches(body, gregexpr("\\[\\[[^]]+\\]\\]", body))[[1]]
if (length(left)) stop("unknown placeholders: ", paste(left, collapse = ", "))

css <- paste0(E$css, "
h1 { font-size: 16pt; line-height: 1.35; margin: 0 0 4pt; }
h2 { font-family: 'Apple SD Gothic Neo', sans-serif; font-size: 13pt; margin: 18pt 0 8pt; break-after: avoid; }
h3 { font-family: 'Apple SD Gothic Neo', sans-serif; font-size: 11pt; margin: 14pt 0 5pt; break-after: avoid; }
body { font-family: 'Apple SD Gothic Neo', 'Noto Sans KR', sans-serif; font-size: 11pt; line-height: 1.3; }  /* team decision 11-24; the serif face mangles χ², R² */
p { margin: 0 0 7pt; } ul { margin: 0 0 8pt; padding-left: 16pt; } li { margin: 0 0 4pt; }
figure { margin: 10pt 0 14pt; }
div.math { margin: 8pt 0 10pt; break-inside: avoid; }
@page { @bottom-center { content: counter(page); font-family: 'Apple SD Gothic Neo', sans-serif; font-size: 9pt; color: #555; } }
ul.refs { list-style: none; padding-left: 0; } ul.refs li { padding-left: 2em; text-indent: -2em; margin: 0 0 3pt; }
h2.appendix { break-before: page; }
.katex { font-size: 1.05em; } .katex-display { margin: 0; }
code { font-family: Menlo, monospace; font-size: 9.5pt; }
pre code { font-family: inherit; font-size: inherit; }
")
KATEX <- "https://cdn.jsdelivr.net/npm/katex@0.16.9/dist/"
render_js <- "document.querySelectorAll('.math').forEach(function (el) {
  katex.render(el.textContent, el, { displayMode: el.dataset.display === '1', throwOnError: true }); });"
html <- paste0("<!doctype html><html lang='ko'><head><meta charset='utf-8'><title>본문 초안</title>",
               "<link rel='stylesheet' href='", KATEX, "katex.min.css'><script src='", KATEX, "katex.min.js'></script>",
               "<style>", css, "</style></head><body>", body, "<script>", render_js, "</script></body></html>")
writeLines(html, OUT_HTML, useBytes = TRUE)
message("wrote ", OUT_HTML, " (placeholders filled: ", paste(used, collapse = ", "), ")")

chrome <- "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
if (file.exists(chrome)) {
  args <- c("--headless=new", "--disable-gpu", "--no-pdf-header-footer", "--allow-file-access-from-files",
            "--virtual-time-budget=20000",                                   # let KaTeX and its fonts load from the CDN
            paste0("--print-to-pdf=", shQuote(normalizePath(OUT_PDF, mustWork = FALSE))),
            shQuote(paste0("file://", normalizePath(OUT_HTML))))
  system2(chrome, args, stdout = FALSE, stderr = FALSE)
  message("wrote ", OUT_PDF)
}
