# Builds the single submission file required by the course guide:
#   submission/<TEAM>_rcode.R = collection code inside if (FALSE) { } + analysis code
#   plus copies of the report PDF, the data csv and the result file under the team's names.
# Run from the "Final Project" folder:  TEAM=Team15 Rscript -e 'source("code/00_build_submission.R", encoding = "EUC-KR")'
# All code files are saved in EUC-KR; this script reads them as EUC-KR and writes the submission file as plain ASCII.
TEAM <- Sys.getenv("TEAM", "Team15")
dir.create("submission", showWarnings = FALSE)
read_euckr <- function(f) { con <- file(f, encoding = "EUC-KR"); on.exit(close(con)); readLines(con) }
collect  <- read_euckr("code/01_collect_data.R")
analysis <- read_euckr("code/02_analysis.R")
analysis <- gsub("Team_result.RData", paste0(TEAM, "_result.RData"), analysis, fixed = TRUE)
analysis <- gsub("data/Data_team.csv", paste0("Data_", sub("^Team", "team", TEAM), ".csv"), analysis, fixed = TRUE)
# Part 3: paper figures and tables (05_paper_tables.R without its local PDF-printing step)
tables <- read_euckr("code/05_paper_tables.R")
cut <- grep('^chrome <- "/Applications', tables)
stopifnot(length(cut) == 1)
tables <- tables[seq_len(cut - 1)]
tables <- gsub("Team_result.RData", paste0(TEAM, "_result.RData"), tables, fixed = TRUE)
# run instructions in the source headers refer to the repository layout; point them at this file
rfile <- paste0(TEAM, "_rcode.R")
collect <- sub("^# Run from the \"Final Project\" folder:$", "# Not run by default (see the header of this file). In the repository it ran as:", collect)
analysis <- sub("^# Run from the \"Final Project\" folder:$", "# Run from the folder holding this file and the csv:", analysis)
analysis <- gsub('source("code/02_analysis.R"', sprintf('source("%s"', rfile), analysis, fixed = TRUE)
analysis <- sub("^(# Outputs: output/[A-Za-z0-9]+_result\\.RData) \\(rename to <team>_result\\.RData\\),$", "\\1,", analysis)
tables[tables == "# Run from \"Final Project\":  Rscript -e 'source(\"code/05_paper_tables.R\", encoding = \"EUC-KR\")'"] <- "# Runs as Part 3 of this file, after Part 2."
tables <- tables[!grepl("^# Part 3 of the submission file \\(appended by 00_build_submission.R", tables)]
# the submission file is plain ASCII, so it parses under any encoding or locale: comments are
# English, and non-ASCII characters in string literals (Korean table captions, Greek letters)
# become \u{....} escapes, which R turns back into the same characters
rm_enc <- function(x) { i <- startsWith(trimws(x), "#"); x[i] <- gsub(', encoding = "EUC-KR"', "", x[i], fixed = TRUE); x }
collect <- rm_enc(collect); analysis <- rm_enc(analysis); tables <- rm_enc(tables)
out <- c(
  "# =============================================================================",
  sprintf("# %s_rcode.R  (FE Final Project, single submission file)", TEAM),
  "# Paper: Why Has Korea's Dependence on U.S. Yields Grown? Larger Shocks versus Stronger Pass-Through",
  "#",
  "# HOW TO RUN",
  "#   1. Put this file and the csv in one folder, with the csv named exactly Data_team15.csv",
  "#      (if the download renamed it, e.g. 'Data_team15 (1).csv', rename it back).",
  "#   2. Start R (4.1 or later; run here on R 4.5.1) with that folder as the working directory",
  "#      (RStudio: Session > Set Working Directory > To Source File Location), install the packages",
  "#      below if needed, and run",
  sprintf("#        source(\"%s\")", rfile),
  sprintf("#      or from a shell:  Rscript %s", rfile),
  "#      The file is plain ASCII, so no encoding argument is needed. It takes about 10-30 minutes.",
  "#   3. Everything is written under output/: the result file, csv tables in output/tables/,",
  "#      and the paper's figures and tables in output/figures/ and output/report/.",
  "#   To compare with the paper, open output/report/paper_tables.html: it shows every table and",
  "#   figure of the paper in paper order and numbering, with the same captions and notes.",
  "#   Part 3 alone (figures and tables) runs in a few seconds from the submitted result file:",
  sprintf("#   put %s_result.RData in output/ and run the code from the line \"Part 3: paper figures and tables\".", TEAM),
  "#",
  "# PARTS",
  "# Part 1 (inside if (FALSE)): data collection. Needs an ECOS API key and the manual",
  "#   KRX/FSS files, so it is not run by default. It produced the submitted csv.",
  sprintf("# Part 2: all analyses, starting from the csv -> output/%s_result.RData (list 'res')", TEAM),
  "#   and output/tables/*.csv. Parts 1-4 of the analysis are supporting checks and appendix B;",
  "#   parts 5 and 6 are the main text. Files not listed below are supporting outputs.",
  "# Part 3: the paper's figures and tables -> output/figures/paper_figure*.svg and",
  "#   output/report/paper_tables.html.",
  "# R packages: sandwich, lmtest, zoo, urca, tseries, glmnet, strucchange, rugarch, ggplot2, vars",
  "#   (parallel, from base R, speeds up the rolling GARCH forecasts). Random seed: set.seed(2026).",
  "# Comments that cite design notes (v6-v9) refer to the authors' notes, written and committed",
  "#   before each analysis was run; they are not part of the submission.",
  "#",
  "# DATA: Data_team15.csv, one row per calendar day on which Korea or the US traded (levels, raw).",
  "#   date; kr_open, us_open = 1 if that market traded",
  "#   kr3y, kr10y, kr1y: Korean government bond (KTB) yields, % (ECOS); cd91: 91-day CD rate, %;",
  "#     base_rate: Bank of Korea base rate, %; krw_usd: KRW per USD, 15:30 close; kospi: KOSPI",
  "#   us2y, us3y, us5y, us10y, us3m: US Treasury yields, % (FRED); effr: effective fed funds rate;",
  "#     vix: VIX; usd_idx: broad dollar index; baa_spread: Baa - 10y spread; nasdaq: NASDAQ composite",
  "#   tp_kw, tp_acm: US 10y term premium (Kim-Wright, FRED; ACM, NY Fed)",
  "#   fut3_net, fut10_net: foreign net buying of 3y / 10y KTB futures, contracts (KRX);",
  "#     fgn_share: foreign holding share of listed KTBs (FSS, monthly); vkospi: VKOSPI (KRX)",
  "#   fomc_day: US date of an FOMC statement; mpc_day: Korean date of a BOK rate decision;",
  "#     next_mpc: date of the next BOK rate decision",
  "#   The main text uses date, kr_open, us_open, kr3y, kr10y, us2y, us3y, us10y, nasdaq and the",
  "#   meeting dates; the other columns are used only in appendix B and supporting checks.",
  "#",
  "# WHERE EACH PAPER ITEM COMES FROM (csv files in output/tables/)",
  "#   Fig. 1  paper_figure1_timing.svg       res$alignment_case",
  "#   Fig. 2  paper_figure2_rolling.svg      res$rolling_beta",
  "#   Fig. 3  paper_figure3_us_share.svg     (a) res$part4$var_model$rolling_fevd, (b) res$part5$cond_vr_year",
  "#   Fig. 4  paper_figure4_persistence.svg  res$part6 (cirf, direct)",
  "#   Tab. 1  paper_table1.csv               Tab. 2  paper_table2.csv",
  "#   Sec. 3.2 same-day coefficient by period  table2c_same_day_by_period.csv",
  "#   Tab. 3  table10_part5_confirmatory.csv, table10b_part5_period_stats.csv, table10d_part5_var_fevd.csv;",
  "#           the 'GARCH' column is the period mean of res$part5$cond_vr, computed in Part 3",
  "#   Sec. 5.2 counterfactual shares        table10g_part5_counterfactual.csv",
  "#   Tab. 4  table11_part6_confirmatory.csv, table11b_part6_cirf.csv, table11d_part6_direct.csv",
  "#   Tab. 5  table11e_part6_variance_channel.csv (VR_star = mean and variance channels together)",
  "#   Sec. 5.1 beta break (sup-Wald)        R4_supwald.csv, R4b_supwald_trimming.csv, table10f_part5_supwald_s2.csv",
  "#   Sec. 6  table10c_part5_robustness.csv (sample and block checks), table10i_part5_posthoc_ci.csv (95% intervals",
  "#           of the post-hoc sample checks), table10h_part5_year_decomposition.csv, table2d_beta_rise_checks.csv,",
  "#           table2e_beta_by_phase.csv,",
  "#           table11c_part6_robustness.csv",
  "#   Tab. A1 appendixA_unit_root.csv  Tab. A2 granger_exogeneity.csv",
  "#   Tab. A3 diagnostics.csv, table11e_part6_variance_channel.csv, table11f_part6_var_roots.csv,",
  "#           table9j_part4_cointegration.csv",
  "#   Tab. B1 paper_tableB1.csv; other appendix B results: table2b_shock_type.csv,",
  "#           table8_part3_holm.csv, table9_part4_confirmatory.csv, table9e_part4_vol_forecast.csv",
  "# =============================================================================",
  "", "if (FALSE) {", collect, "}  # end of data collection", "", analysis,
  "", "# ============================== Part 3: paper figures and tables ==============================",
  tables)
# escape every remaining non-ASCII character (all inside string literals; checked by parsing below)
esc <- function(x) vapply(x, function(l) {
  cp <- utf8ToInt(l); if (all(cp < 128)) return(l)
  paste(vapply(cp, function(k) if (k < 128) intToUtf8(k) else if (k <= 0xFFFF) sprintf("\\u{%04X}", k) else sprintf("\\U{%08X}", k), ""), collapse = "")
}, "", USE.NAMES = FALSE)
pd <- getParseData(parse(text = out, keep.source = TRUE)); pd <- pd[pd$terminal & grepl("[^\x01-\x7f]", pd$text), ]
if (any(pd$token != "STR_CONST")) stop("non-ASCII outside string literals: lines ", paste(unique(pd$line1[pd$token != "STR_CONST"]), collapse = ", "))
out_esc <- esc(out)
stopifnot(!any(grepl("[^\x01-\x7f]", out_esc)))
# the escaped file must evaluate to the same strings
p0 <- getParseData(parse(text = out, keep.source = TRUE)); p1 <- getParseData(parse(text = out_esc, keep.source = TRUE))
s0 <- getParseText(p0, p0$id[p0$token == "STR_CONST"]); s1 <- getParseText(p1, p1$id[p1$token == "STR_CONST"])
stopifnot(length(s0) == length(s1), identical(lapply(s0, function(z) eval(parse(text = z))), lapply(s1, function(z) eval(parse(text = z)))))
out <- out_esc
writeLines(out, file.path("submission", paste0(TEAM, "_rcode.R")), useBytes = TRUE)
message("wrote submission/", TEAM, "_rcode.R (", length(out), " lines)")
# the other three submission files (git keeps only the rcode; originals live in reports/, data/, output/)
cp <- c("reports/본문_초안.pdf" = paste0(TEAM, "_report.pdf"),
        "data/Data_team.csv"   = paste0("Data_", sub("^Team", "team", TEAM), ".csv"),
        "output/Team_result.RData" = paste0(TEAM, "_result.RData"))
for (f in names(cp)) stopifnot(file.copy(f, file.path("submission", cp[[f]]), overwrite = TRUE))
message("copied ", paste(cp, collapse = ", "))
