# =============================================================================
# 06_paper_draft.R
# Assembles the paper draft: the section texts in paper/*.md (in file-name order)
# with tables and figures from 05_paper_tables.R put where the text has a line
# "[[표 n]]" or "[[그림 n]]". Output: reports/본문_초안.pdf.
# Run from "Final Project":  Rscript code/06_paper_draft.R
# Not part of the submission file.
# =============================================================================
library(commonmark)
E <- new.env()
sys.source("code/05_paper_tables.R", envir = E)       # builds T1-T8, TD, TM, TG, F1-F3, FD, FM, appendix tables (and refreshes the table preview)
OUT_HTML <- "output/report/paper_draft.html"
OUT_PDF  <- "reports/본문_초안.pdf"

# design v9 layout: main text = baseline, US share and decomposition (v8), persistence and variance channel (v9);
# appendix B = the first question (v6-v7). Tables built under older numbers get their caption number replaced.
relabel <- function(b, k, from = NULL, to = NULL) {
  b <- sub("<figcaption>(표|그림) [^.]+\\.", paste0("<figcaption>", k, "."), b)
  if (!is.null(from)) for (i in seq_along(from)) b <- gsub(from[i], to[i], b, fixed = TRUE)
  b }
blocks <- c("표 1" = E$T1, "표 2" = E$T2, "표 3" = E$TD, "표 4" = E$TM, "표 5" = E$TG,
            "그림 1" = E$F1, "그림 2" = E$F2, "그림 3" = E$FD, "그림 4" = E$FM,
            "표 A1" = E$TA1, "표 A2" = relabel(E$TA6, "표 A2"), "표 A3" = relabel(E$TA7, "표 A3", "표 A3은", "표 A2는"),
            "표 B1" = relabel(E$T3, "표 B1", "식 (4)", "식 (B1)"), "표 B2" = relabel(E$T4, "표 B2"), "표 B3" = relabel(E$T7, "표 B3"))
blocks <- gsub("<br><span class='src'>.*?</span>", "", blocks, perl = TRUE)   # source-file lines are for the table preview only
files <- sort(list.files("paper", pattern = "\\.md$", full.names = TRUE))
stopifnot(length(files) > 0)
md_text <- function(f) gsub("(?s)<!--.*?-->", "", paste(readLines(f, encoding = "UTF-8"), collapse = "\n"), perl = TRUE)  # drop editor notes
body <- paste(sapply(files, function(f) markdown_html(md_text(f), extensions = TRUE, smart = FALSE)), collapse = "\n")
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
pre { font-family: 'Apple SD Gothic Neo', sans-serif; font-size: 10pt; line-height: 1.45; margin: 6pt 0 9pt 12pt; white-space: pre-wrap; break-inside: avoid; }  /* equations */
code { font-family: Menlo, monospace; font-size: 9.5pt; }
pre code { font-family: inherit; font-size: inherit; }
")
html <- paste0("<!doctype html><html lang='ko'><head><meta charset='utf-8'><title>본문 초안</title><style>", css, "</style></head><body>",
               body, "</body></html>")
writeLines(html, OUT_HTML, useBytes = TRUE)
message("wrote ", OUT_HTML, " (placeholders filled: ", paste(used, collapse = ", "), ")")

chrome <- "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
if (file.exists(chrome)) {
  args <- c("--headless=new", "--disable-gpu", "--no-pdf-header-footer", "--allow-file-access-from-files",
            paste0("--print-to-pdf=", shQuote(normalizePath(OUT_PDF, mustWork = FALSE))),
            shQuote(paste0("file://", normalizePath(OUT_HTML))))
  system2(chrome, args, stdout = FALSE, stderr = FALSE)
  message("wrote ", OUT_PDF)
}
