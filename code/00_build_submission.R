# Builds the single submission file required by the course guide:
#   submission/<TEAM>_rcode.R = collection code inside if (FALSE) { } + analysis code
#   plus copies of the report PDF, the data csv and the result file under the team's names.
# Run from the "Final Project" folder:  TEAM=Team15 Rscript code/00_build_submission.R
TEAM <- Sys.getenv("TEAM", "Team15")
dir.create("submission", showWarnings = FALSE)
collect  <- readLines("code/01_collect_data.R", encoding = "UTF-8")
analysis <- readLines("code/02_analysis.R", encoding = "UTF-8")
analysis <- gsub("Team_result.RData", paste0(TEAM, "_result.RData"), analysis, fixed = TRUE)
analysis <- gsub("data/Data_team.csv", paste0("Data_", sub("^Team", "team", TEAM), ".csv"), analysis, fixed = TRUE)
# Part 3: paper figures and tables (05_paper_tables.R without its local PDF-printing step)
tables <- readLines("code/05_paper_tables.R", encoding = "UTF-8")
cut <- grep('^chrome <- "/Applications', tables)
stopifnot(length(cut) == 1)
tables <- tables[seq_len(cut - 1)]
tables <- gsub("Team_result.RData", paste0(TEAM, "_result.RData"), tables, fixed = TRUE)
out <- c(
  "# =============================================================================",
  sprintf("# %s_rcode.R  (FE Final Project, single submission file)", TEAM),
  "# Paper: 국고채 금리의 미국 의존은 왜 커졌나: 충격 확대와 전이 강화의 분해",
  "#",
  "# HOW TO RUN: put this file and the csv in one folder and run  Rscript <this file>",
  "#   (about 10-30 minutes). Everything is written under output/; all csv files below are in output/tables/.",
  "# Part 1 (inside if (FALSE)): data collection. Needs an ECOS API key and the manual",
  "#   KRX/FSS files, so it is not run by default. It produced the submitted csv.",
  "# Part 2: all analyses, starting from the csv -> output/<team>_result.RData (list 'res')",
  "#   and output/tables/*.csv.",
  "# Part 3: the paper's figures and tables -> output/figures/paper_figure*.svg and",
  "#   output/report/paper_tables.html (all tables in paper order, with captions and notes).",
  "#",
  "# WHERE EACH PAPER ITEM COMES FROM",
  "#   Fig. 1  paper_figure1_timing.svg       res$alignment_case",
  "#   Fig. 2  paper_figure2_rolling.svg      res$rolling_beta",
  "#   Fig. 3  paper_figure3_us_share.svg     res$part5 (var_fevd, cond_vr_year)",
  "#   Fig. 4  paper_figure4_persistence.svg  res$part6 (cirf, direct)",
  "#   Tab. 1  paper_table1.csv               Tab. 2  paper_table2.csv",
  "#   Tab. 3  table10_part5_confirmatory.csv, table10b_part5_period_stats.csv, table10d_part5_var_fevd.csv,",
  "#           table10e_part5_conditional_vr_year.csv (Fig. 3)",
  "#   Sec. 5.2 counterfactual shares        table10g_part5_counterfactual.csv",
  "#   Tab. 4  table11_part6_confirmatory.csv, table11b_part6_cirf.csv, table11d_part6_direct.csv",
  "#   Tab. 5  table11e_part6_variance_channel.csv",
  "#   Sec. 6  table10c_part5_robustness.csv, table11c_part6_robustness.csv",
  "#   Tab. A1 appendixA_unit_root.csv  Tab. A2 granger_exogeneity.csv",
  "#   Tab. A3 diagnostics.csv, table11e_part6_variance_channel.csv, table11f_part6_var_roots.csv,",
  "#           table9j_part4_cointegration.csv",
  "#   Tab. B1 paper_table3.csv",
  "# =============================================================================",
  "", "if (FALSE) {", collect, "}  # end of data collection", "", analysis,
  "", "# ============================== Part 3: paper figures and tables ==============================",
  tables)
writeLines(out, file.path("submission", paste0(TEAM, "_rcode.R")), useBytes = TRUE)
message("wrote submission/", TEAM, "_rcode.R (", length(out), " lines)")
# the other three submission files (git keeps only the rcode; originals live in reports/, data/, output/)
cp <- c("reports/본문_초안.pdf" = paste0(TEAM, "_report.pdf"),
        "data/Data_team.csv"   = paste0("Data_", sub("^Team", "team", TEAM), ".csv"),
        "output/Team_result.RData" = paste0(TEAM, "_result.RData"))
for (f in names(cp)) stopifnot(file.copy(f, file.path("submission", cp[[f]]), overwrite = TRUE))
message("copied ", paste(cp, collapse = ", "))
