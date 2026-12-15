# =============================================================================
# Team15_rcode.R  (FE Final Project, single submission file)
# Paper: Why Has Korea's Dependence on U.S. Yields Grown? Larger Shocks versus Stronger Pass-Through
#
# HOW TO RUN
#   1. Put this file and the csv in one folder, with the csv named exactly Data_team15.csv
#      (if the download renamed it, e.g. 'Data_team15 (1).csv', rename it back).
#   2. Start R (4.1 or later; run here on R 4.5.1) with that folder as the working directory
#      (RStudio: Session > Set Working Directory > To Source File Location), install the packages
#      below if needed, and run
#        source("Team15_rcode.R")
#      or from a shell:  Rscript Team15_rcode.R
#      The file is plain ASCII, so no encoding argument is needed. It takes about 10-30 minutes.
#   3. Everything is written under output/: the result file, csv tables in output/tables/,
#      and the paper's figures and tables in output/figures/ and output/report/.
#   To compare with the paper, open output/report/paper_tables.html: it shows every table and
#   figure of the paper in paper order and numbering, with the same captions and notes.
#   Part 3 alone (figures and tables) runs in a few seconds from the submitted result file:
#   put Team15_result.RData in output/ and run the code from the line "Part 3: paper figures and tables".
#
# PARTS
# Part 1 (inside if (FALSE)): data collection. Needs an ECOS API key and the manual
#   KRX/FSS files, so it is not run by default. It produced the submitted csv.
# Part 2: all analyses, starting from the csv -> output/Team15_result.RData (list 'res')
#   and output/tables/*.csv. Parts 1-4 of the analysis are supporting checks and appendix B;
#   parts 5 and 6 are the main text. Files not listed below are supporting outputs.
# Part 3: the paper's figures and tables -> output/figures/paper_figure*.svg and
#   output/report/paper_tables.html.
# R packages: sandwich, lmtest, zoo, urca, tseries, glmnet, strucchange, rugarch, ggplot2, vars
#   (parallel, from base R, speeds up the rolling GARCH forecasts). Random seed: set.seed(2026).
# Comments that cite design notes (v6-v9) refer to the authors' notes, written and committed
#   before each analysis was run; they are not part of the submission.
#
# DATA: Data_team15.csv, one row per calendar day on which Korea or the US traded (levels, raw).
#   date; kr_open, us_open = 1 if that market traded
#   kr3y, kr10y, kr1y: Korean government bond (KTB) yields, % (ECOS); cd91: 91-day CD rate, %;
#     base_rate: Bank of Korea base rate, %; krw_usd: KRW per USD, 15:30 close; kospi: KOSPI
#   us2y, us3y, us5y, us10y, us3m: US Treasury yields, % (FRED); effr: effective fed funds rate;
#     vix: VIX; usd_idx: broad dollar index; baa_spread: Baa - 10y spread; nasdaq: NASDAQ composite
#   tp_kw, tp_acm: US 10y term premium (Kim-Wright, FRED; ACM, NY Fed)
#   fut3_net, fut10_net: foreign net buying of 3y / 10y KTB futures, contracts (KRX);
#     fgn_share: foreign holding share of listed KTBs (FSS, monthly); vkospi: VKOSPI (KRX)
#   fomc_day: US date of an FOMC statement; mpc_day: Korean date of a BOK rate decision;
#     next_mpc: date of the next BOK rate decision
#   The main text uses date, kr_open, us_open, kr3y, kr10y, us2y, us3y, us10y, nasdaq and the
#   meeting dates; the other columns are used only in appendix B and supporting checks.
#
# WHERE EACH PAPER ITEM COMES FROM (csv files in output/tables/)
#   Fig. 1  paper_figure1_timing.svg       res$alignment_case
#   Fig. 2  paper_figure2_rolling.svg      res$rolling_beta
#   Fig. 3  paper_figure3_us_share.svg     (a) res$part4$var_model$rolling_fevd, (b) res$part5$cond_vr_year
#   Fig. 4  paper_figure4_persistence.svg  res$part6 (cirf, direct)
#   Tab. 1  paper_table1.csv               Tab. 2  paper_table2.csv
#   Sec. 3.2 same-day coefficient by period  table2c_same_day_by_period.csv
#   Tab. 3  table10_part5_confirmatory.csv, table10b_part5_period_stats.csv, table10d_part5_var_fevd.csv;
#           the 'GARCH' column is the period mean of res$part5$cond_vr, computed in Part 3
#   Sec. 5.2 counterfactual shares        table10g_part5_counterfactual.csv
#   Tab. 4  table11_part6_confirmatory.csv, table11b_part6_cirf.csv, table11d_part6_direct.csv
#   Tab. 5  table11e_part6_variance_channel.csv (VR_star = mean and variance channels together)
#   Sec. 5.1 beta break (sup-Wald)        R4_supwald.csv, R4b_supwald_trimming.csv, table10f_part5_supwald_s2.csv
#   Sec. 6  table10c_part5_robustness.csv (sample and block checks), table10i_part5_posthoc_ci.csv (95% intervals
#           of the post-hoc sample checks), table10h_part5_year_decomposition.csv, table2d_beta_rise_checks.csv,
#           table2e_beta_by_phase.csv,
#           table11c_part6_robustness.csv
#   Tab. A1 appendixA_unit_root.csv  Tab. A2 granger_exogeneity.csv
#   Tab. A3 diagnostics.csv, table11e_part6_variance_channel.csv, table11f_part6_var_roots.csv,
#           table9j_part4_cointegration.csv
#   Tab. B1 paper_tableB1.csv; other appendix B results: table2b_shock_type.csv,
#           table8_part3_holm.csv, table9_part4_confirmatory.csv, table9e_part4_vol_forecast.csv
# =============================================================================

if (FALSE) {
# =============================================================================
# 01_collect_data.R
# FE Final Project: data collection for "why has the U.S. share of Korean government
# bond yield variation grown?" (U.S. Treasury and Korean government bond yields, 2010-2026).
#
# Builds data/Data_team.csv: one row per calendar day on which Korea or the US
# traded, with raw daily LEVELS of every series. Derived variables (shock s,
# target dy, gaps, z-scores, volatility) are built in the analysis code.
#
# In the submitted single R file this whole script goes inside
#   if (FALSE) { ... }
# so the TA can start from the csv without API keys.
#
# Not run by default (see the header of this file). In the repository it ran as:
#   Rscript -e 'source("code/01_collect_data.R")'
#
# Requirements
#   - ECOS API key in the environment variable ECOS_API_KEY
#     (free: https://ecos.bok.or.kr/api/). Put it in ~/.Renviron, never in git.
#   - Manual files in data_raw/ (optional; missing files become NA columns):
#       original/krx_futures/fut3_YYYY.csv, fut10_YYYY.csv : KRX downloads as-is
#                             (foreign net buying of 3y / 10y KTB futures, contracts)
#       original/krx_vkospi/vkospi_YYYY.csv : KRX VKOSPI downloads as-is (close)
#       fgn_share.csv       : pub_date, fgn_share (built by data_raw/fss_fgn_share.py)
#                             (foreign share of listed bonds, %, by publication date,
#                              YYYY-MM-DD)
#
# Optional overrides (for quick tests): COLLECT_START, COLLECT_END (YYYY-MM-DD),
# ECOS_PAGE_SIZE (rows per ECOS request; use 10 with the "sample" key).
# =============================================================================

suppressPackageStartupMessages({
  library(httr)
  library(jsonlite)
  library(readxl)
  library(rvest)
})

# ---- settings -----------------------------------------------------------------
# Collect from 2009 so 250-day z-scores and 20-day volatility exist on 2010-01-04.
START <- as.Date(Sys.getenv("COLLECT_START", "2009-01-01"))
END   <- as.Date(Sys.getenv("COLLECT_END",   "2026-10-30"))
ECOS_KEY  <- Sys.getenv("ECOS_API_KEY")
ECOS_PAGE <- as.integer(Sys.getenv("ECOS_PAGE_SIZE", "10000"))
UA <- user_agent("Mozilla/5.0 (FE final project data collection)")
UA_FRED <- user_agent("curl/8.7.1")   # FRED rejects browser-like agents from scripts

OUT_DIR <- "data"
RAW_DIR <- "data_raw"
OUT_CSV <- file.path(OUT_DIR, "Data_team.csv")   # rename to Data_<team number>.csv

if (ECOS_KEY == "") stop("Set ECOS_API_KEY (see header).")
dir.create(OUT_DIR, showWarnings = FALSE)

fmt <- function(d, f = "%Y%m%d") format(d, f)

# ---- ECOS (Bank of Korea) ------------------------------------------------------
# One item of one daily table, paged. Returns data.frame(date, value).
ecos_get <- function(stat, item, name) {
  base <- "https://ecos.bok.or.kr/api/StatisticSearch"
  rows <- list(); from <- 1
  repeat {
    to  <- from + ECOS_PAGE - 1
    url <- sprintf("%s/%s/json/kr/%d/%d/%s/D/%s/%s/%s",
                   base, ECOS_KEY, from, to, stat, fmt(START), fmt(END), item)
    res <- RETRY("GET", url, UA, times = 3, timeout(60))
    js  <- fromJSON(content(res, "text", encoding = "UTF-8"))
    if (is.null(js$StatisticSearch)) {
      msg <- js$RESULT$MESSAGE
      if (!is.null(js$RESULT$CODE) && js$RESULT$CODE == "INFO-200") break  # no data
      stop(sprintf("ECOS %s/%s: %s", stat, item, msg))
    }
    rows[[length(rows) + 1]] <- js$StatisticSearch$row[, c("TIME", "DATA_VALUE")]
    total <- js$StatisticSearch$list_total_count
    if (to >= total) break
    from <- to + 1
  }
  d <- do.call(rbind, rows)
  out <- data.frame(date  = as.Date(d$TIME, "%Y%m%d"),
                    value = suppressWarnings(as.numeric(d$DATA_VALUE)))
  names(out)[2] <- name
  out
}

# ---- FRED (no key needed for the csv endpoint) --------------------------------
fred_get <- function(id, name) {
  url <- sprintf("https://fred.stlouisfed.org/graph/fredgraph.csv?id=%s&cosd=%s&coed=%s",
                 id, fmt(START, "%Y-%m-%d"), fmt(END, "%Y-%m-%d"))
  res <- RETRY("GET", url, UA_FRED, times = 3, timeout(60))
  stop_for_status(res)
  d <- read.csv(text = content(res, "text", encoding = "UTF-8"),
                na.strings = c(".", ""), stringsAsFactors = FALSE)
  out <- data.frame(date = as.Date(d[[1]]), value = as.numeric(d[[2]]))
  names(out)[2] <- name
  out
}

# ---- ACM 10-year term premium (New York Fed, daily sheet) ---------------------
acm_get <- function() {
  url <- "https://www.newyorkfed.org/medialibrary/media/research/data_indicators/ACMTermPremium.xls"
  tmp <- tempfile(fileext = ".xls")
  RETRY("GET", url, UA, times = 3, timeout(120), write_disk(tmp, overwrite = TRUE))
  d <- read_excel(tmp, sheet = "ACM Daily")
  # DATE looks like "12-Nov-2026"; parse month names without relying on locale
  p <- strsplit(d$DATE, "-")
  date <- as.Date(sprintf("%s-%02d-%s", sapply(p, `[`, 3),
                          match(sapply(p, `[`, 2), month.abb), sapply(p, `[`, 1)))
  out <- data.frame(date = date, tp_acm = as.numeric(d$ACMTP10))
  out[out$date >= START & out$date <= END, ]
}

# ---- FOMC statement dates (Federal Reserve website) ---------------------------
# Recent years: fomccalendars.htm. Older years: fomchistoricalYYYY.htm.
# Keeps scheduled and unscheduled meetings; drops notation votes and cancelled
# meetings. The statement date is the last day of the meeting.
fomc_dates <- function(years) {
  month_num <- function(m) match(tolower(substr(m, 1, 3)), tolower(month.abb))
  last_day <- function(year, month_txt, day_txt) {
    m <- tail(strsplit(month_txt, "/")[[1]], 1)
    d <- tail(regmatches(day_txt, gregexpr("[0-9]+", day_txt))[[1]], 1)
    as.Date(sprintf("%d-%02d-%02d", year, month_num(m), as.integer(d)))
  }
  out <- as.Date(character())

  cal <- read_html(RETRY("GET", "https://www.federalreserve.gov/monetarypolicy/fomccalendars.htm",
                         UA, times = 3, timeout(60)))
  cal_years <- integer()
  for (p in html_elements(cal, ".panel.panel-default")) {
    y <- as.integer(regmatches(html_text2(html_element(p, ".panel-heading")),
                               regexpr("[0-9]{4}", html_text2(html_element(p, ".panel-heading")))))
    if (is.na(y)) next
    cal_years <- c(cal_years, y)
    if (!y %in% years) next
    for (m in html_elements(p, ".fomc-meeting")) {
      mon <- html_text2(html_element(m, ".fomc-meeting__month"))
      day <- html_text2(html_element(m, ".fomc-meeting__date"))
      if (grepl("notation|cancel", day, ignore.case = TRUE)) next
      out <- c(out, last_day(y, mon, gsub("\\([^)]*\\)|\\*", "", day)))
    }
  }

  for (y in setdiff(years, cal_years)) {
    url <- sprintf("https://www.federalreserve.gov/monetarypolicy/fomchistorical%d.htm", y)
    pg  <- read_html(RETRY("GET", url, UA, times = 3, timeout(60)))
    for (h in html_text2(html_elements(pg, "h5"))) {
      if (!grepl("Meeting", h) || grepl("cancel|notation", h, ignore.case = TRUE)) next
      txt <- trimws(sub("Meeting.*$", "", gsub("\\([^)]*\\)", "", h)))   # "January 27-28"
      mons <- regmatches(txt, gregexpr("[A-Za-z]+", txt))[[1]]
      out <- c(out, last_day(y, tail(mons, 1), txt))
    }
    Sys.sleep(0.5)
  }
  # 2020-03-02 unscheduled call: the statement was released on 2020-03-03
  out[out == as.Date("2020-03-02")] <- as.Date("2020-03-03")
  sort(unique(out))
}

# ---- Monetary Policy Committee decision dates (Bank of Korea website) ---------
mpc_dates <- function(years) {
  out <- as.Date(character())
  for (y in years) {
    url <- sprintf("https://www.bok.or.kr/portal/singl/crncyPolicyDrcMtg/listYear.do?mtgSe=A&menuNo=200755&pYear=%d", y)
    txt <- content(RETRY("GET", url, UA, times = 3, timeout(60)), "text", encoding = "UTF-8")
    md  <- regmatches(txt, gregexpr("[0-9]{2}\u{C6D4} [0-9]{2}\u{C77C}\\(", txt))[[1]]
    if (length(md) == 0) warning("No MPC dates found for ", y)
    mm <- as.integer(substr(md, 1, 2)); dd <- as.integer(substr(md, 5, 6))
    out <- c(out, as.Date(sprintf("%d-%02d-%02d", y, mm, dd)))
    Sys.sleep(0.5)
  }
  sort(unique(out))
}

# ---- manual files ----------------------------------------------------------------
# KRX downloads saved unchanged as data_raw/original/krx_*/<prefix>_<start year>.csv (CP949,
# first column is the date "YYYY/MM/DD"). Stacks every chunk and keeps one column:
#   futures (fut3, fut10): "foreign total" column = foreign daily net buying, contracts, regular session
#   vkospi             : "close" column = daily close
read_krx <- function(prefix, name, col) {
  fs <- list.files(file.path(RAW_DIR, "original"), sprintf("^%s_[0-9]{4}\\.csv$", prefix),
                   full.names = TRUE, recursive = TRUE)   # krx_futures/, krx_vkospi/
  if (length(fs) == 0) return(NULL)
  d <- do.call(rbind, lapply(fs, function(f) {
    x <- read.csv(f, fileEncoding = "CP949", check.names = FALSE)
    if (!col %in% names(x)) stop(f, ": no column ", col)
    data.frame(date = as.Date(x[[1]], "%Y/%m/%d"), value = as.numeric(x[[col]]))
  }))
  if (anyDuplicated(d$date)) stop(prefix, ": overlapping download periods")
  names(d)[2] <- name
  d[order(d$date), ]
}

read_manual <- function(file, cols) {
  path <- file.path(RAW_DIR, file)
  if (!file.exists(path)) {
    warning(path, " not found: columns ", paste(cols, collapse = ", "), " will be NA")
    return(NULL)
  }
  d <- read.csv(path, stringsAsFactors = FALSE)
  miss <- setdiff(c(names(d)[1], cols), names(d))
  if (length(miss)) stop(path, " is missing columns: ", paste(miss, collapse = ", "))
  d[[1]] <- as.Date(d[[1]])
  d[, c(names(d)[1], cols)]
}

# ---- collect --------------------------------------------------------------------
message("ECOS ...")
ecos <- list(
  ecos_get("817Y002", "010200000", "kr3y"),       # KTB 3y
  ecos_get("817Y002", "010210000", "kr10y"),      # KTB 10y
  ecos_get("817Y002", "010190000", "kr1y"),       # KTB 1y
  ecos_get("817Y002", "010502000", "cd91"),       # CD 91d
  ecos_get("722Y001", "0101000",   "base_rate"),  # BOK base rate
  # KRW/USD 15:30 close. Not 731Y001 (the "basic rate"): that rate is set from the previous
  # day's trades, so it lags the market by one day.
  ecos_get("731Y003", "0000003",   "krw_usd"),    # KRW/USD close 15:30
  ecos_get("802Y001", "0001000",   "kospi")       # KOSPI
)

message("FRED ...")
fred <- list(
  fred_get("DGS2",        "us2y"),
  fred_get("DGS3",        "us3y"),        # robustness R1 (same-maturity shock for KTB 3y)
  fred_get("DGS5",        "us5y"),        # robustness R1
  fred_get("DGS10",       "us10y"),
  fred_get("DGS3MO",      "us3m"),
  fred_get("DFF",         "effr"),        # value for day d is published on d+1 (see doc)
  fred_get("VIXCLS",      "vix"),
  fred_get("DTWEXBGS",    "usd_idx"),
  fred_get("BAA10Y",      "baa_spread"),
  fred_get("THREEFYTP10", "tp_kw"),
  fred_get("NASDAQCOM",   "nasdaq")       # shock type (Hoek, Kamin & Yoldas 2022)
)

message("ACM ...")
acm <- acm_get()

message("FOMC and MPC dates ...")
yrs  <- as.integer(format(START, "%Y")):as.integer(format(END, "%Y"))
fomc <- fomc_dates(yrs)
mpc  <- mpc_dates(yrs)
fomc <- fomc[fomc >= START & fomc <= END]
mpc_all <- mpc                                   # keeps scheduled meetings after END
mpc  <- mpc[mpc >= START & mpc <= END]

message("Manual files ...")
krx_files <- list(fut3 = c("fut3_net", "\u{C678}\u{AD6D}\u{C778} \u{D569}\u{ACC4}"), fut10 = c("fut10_net", "\u{C678}\u{AD6D}\u{C778} \u{D569}\u{ACC4}"),
                  vkospi = c("vkospi", "\u{C885}\u{AC00}"))
krx <- Filter(Negate(is.null), lapply(names(krx_files), function(p) {
  d <- read_krx(p, krx_files[[p]][1], krx_files[[p]][2])
  if (is.null(d)) warning("No data_raw/original/", p, "_*.csv files: ",
                          krx_files[[p]][1], " will be NA")
  d
}))
fgn <- read_manual("fgn_share.csv", "fgn_share")

# ---- merge on the union of Korean and US trading days --------------------------
series <- c(ecos, fred, list(acm), krx)
df <- Reduce(function(a, b) merge(a, b, by = "date", all = TRUE), series)
df <- df[df$date >= START & df$date <= END, ]

# Korean trading day = KTB quote AND KOSPI close. On the exchange's year-end
# holiday (last business day of December) ECOS still posts a stale KTB quote
# (change ~0) but no KOSPI, so those days count as closed.
df$kr_open <- as.integer(!is.na(df$kr3y) & !is.na(df$kospi))
df$us_open <- as.integer(!is.na(df$us10y))
df <- df[df$kr_open == 1 | df$us_open == 1, ]     # drops weekends and joint holidays

# Base rate is published for every calendar day; carry it to any remaining gap
locf <- function(x) { i <- cummax(seq_along(x) * !is.na(x)); x[i[i > 0]] -> v; c(rep(NA, sum(i == 0)), v) }
df$base_rate <- locf(df$base_rate)

# Monthly foreign share: value in force = latest publication on or before each date
if (!is.null(fgn)) {
  fgn <- fgn[order(fgn$pub_date), ]
  i <- findInterval(df$date, fgn$pub_date)
  df$fgn_share <- ifelse(i > 0, fgn$fgn_share[pmax(i, 1)], NA)
}

for (v in c("fut3_net", "fut10_net", "vkospi", "fgn_share"))
  if (!v %in% names(df)) df[[v]] <- NA_real_

# KRX data error: VKOSPI 2019-04-10 closes at 30.40 (open 12.91, prior and next close
# 12.67 / 12.29) while KOSPI and VIX are flat. Raw file kept as downloaded; value set NA.
df$vkospi[df$date == as.Date("2019-04-10")] <- NA

# FOMC action on a US non-trading day (2020-03-15, Sunday emergency cut): markets first
# react on the next US trading day, so the dummy goes there.
us_days <- df$date[df$us_open == 1]
fomc <- sort(unique(as.Date(sapply(fomc, function(f) min(us_days[us_days >= f])))))
df$fomc_day <- as.integer(df$date %in% fomc)   # US date of the FOMC statement
df$mpc_day  <- as.integer(df$date %in% mpc)    # Korean date of the MPC decision
# Next MPC decision strictly after each date (for days_to_mpc); may fall after END
df$next_mpc <- mpc_all[findInterval(df$date, mpc_all) + 1]

cols <- c("date", "kr_open", "us_open",
          "kr3y", "kr10y", "us2y", "us3y", "us5y", "us10y",         # targets, shocks
          "kr1y", "cd91", "base_rate", "effr", "us3m",              # H1, H2 inputs
          "fut3_net", "fut10_net", "fgn_share",                     # H2
          "vix", "krw_usd", "vkospi", "usd_idx", "baa_spread",      # H3
          "tp_kw", "tp_acm", "kospi", "nasdaq",                     # controls
          "fomc_day", "mpc_day", "next_mpc")
df <- df[order(df$date), cols]

# ---- checks ---------------------------------------------------------------------
stopifnot(!anyDuplicated(df$date), !is.unsorted(df$date))
stopifnot(all(df$kr3y > -1 & df$kr3y < 20, na.rm = TRUE),
          all(df$us10y > -1 & df$us10y < 20, na.rm = TRUE))
if (any(df$fomc_day == 1 & df$us_open == 0)) warning("FOMC date on a US non-trading day")
if (any(df$mpc_day == 1 & df$kr_open == 0))  warning("MPC date on a Korean non-trading day")
if (anyNA(df$next_mpc)) warning("next_mpc missing: MPC schedule ends before some dates")

cover <- data.frame(
  variable = cols[-1],
  first    = sapply(cols[-1], function(v) as.character(df$date[which(!is.na(df[[v]]))[1]])),
  na_share = round(sapply(cols[-1], function(v) mean(is.na(df[[v]]))), 3)
)
print(cover, row.names = FALSE)
message(sprintf("FOMC dates: %d, MPC dates: %d", length(fomc), length(mpc)))

write.csv(df, OUT_CSV, row.names = FALSE)
message("Wrote ", OUT_CSV, " (", nrow(df), " rows)")
}  # end of data collection

# =============================================================================
# 02_analysis.R
# FE Final Project: why has the U.S. share of daily Korean government bond yield
# variation grown? (paper: parts 5 and 6 below = main text; parts 1-4 = appendix B and
# supporting checks). Runs on Data_team15.csv. The design history below explains the
# order in which analyses were fixed before estimation.
#
# Run from the folder holding this file and the csv:
#   Rscript -e 'source("Team15_rcode.R")'            # everything
#
# Outputs: output/Team15_result.RData,
#          output/tables/*.csv, output/figures/*.png (supporting plots; the paper's figures are svg, Part 3)
#
# Decisions fixed before estimation (see the data preprocessing note in docs/ and the data review):
#   - All tests are two-sided. The outline's predicted signs are reported next to
#     each estimate, but a significant opposite sign is read as evidence, not a null.
#   - Main hypothesis model adds trend and s x trend (trend = standardized date).
#     The spillover beta trends up over the sample, so slow-moving conditions would
#     otherwise pick up the trend. The no-trend model is reported alongside.
#   - Forecasting models (4-5) do not use the trend: a 1,000-day window does not
#     support extrapolating it.
#   - Variables follow the variable selection note in docs/: 3 representatives (H1-H3),
#     8 LASSO candidates, and the shock type mon (Hoek, Kamin & Yoldas 2022). mon = 1 when
#     the NASDAQ return over the same US days as s has the opposite sign to s.
#   - Design v6 (design note v6 in docs/) takes precedence:
#     part 1 = pre-registered model WITHOUT mon, specs A (trend) and B (no trend), plus
#     C/D with mon as robustness (4-3a); part 3 = N2 FLAT, N3 GARCH-X by shock type,
#     N5 M4 vs M1, N7 M4 vs M2 (no mon in M1/M2), Holm over the 8 tests.
#     The older 4-3 tables (with mon) and R1-R11 (spec C base) are kept for reference.
#   - Design v7 (design note v7 in docs/, committed before running): part 4 =
#     volatility spillover with course models (4-9): GARCH-X with log VIX as a persistent
#     covariate (V1), s^2 coefficient by VIX regime (V2), rolling GARCH volatility forecasts
#     compared by QLIKE/DMW (V3, V4); Holm over the 8 tests. VaR, direct multi-horizon
#     regressions, a 4-variable VAR and cointegration tests are descriptive.
#     The rolling GARCH forecasts (ugarchroll) take several minutes; a 'parallel' cluster is used.
#   - Design v8 (design note v8 in docs/, committed before running): part 5 = why the US share
#     of KTB yield variance rose. Variance ratio from the baseline regression, 2010-2019 vs
#     2020-2026, exact logit decomposition into US shock size, pass-through and Korea-specific
#     variance (4-10); moving block bootstrap (20 days, 1,999 draws), L2-L5 x 2 maturities, Holm
#     over 8. VAR FEVD by period, GARCH conditional variance ratio and a sup-Wald break in s^2
#     are descriptive. P5_B sets the number of bootstrap draws (default 1999).
#   - Design v9 (design note v9 in docs/, committed before running): part 6 = does the
#     stronger pass-through persist, and do US shocks also enter through the variance (4-11).
#     VAR cumulative responses to a 1 bp US move by period, M1-M2 x 2 maturities, Holm over 4,
#     same block bootstrap (P5_B draws); direct multi-horizon regressions by period as a check;
#     GARCH-X by period and the variance-channel share VS (descriptive).
#   - Robustness set in the designs before running (reported only, outside the Holm families):
#     block length 10 / 60 days and the late period without 2020 (v8), VAR lag 2 (v9). The US 3y
#     shock for the 3y target was added on 11-30, after the main results (11-26) but with its
#     reading rule written down before it was run.
#   - Post-hoc checks, added after seeing results (reported only, outside the Holm families,
#     marked 'post-hoc' where they are computed; paper section in brackets):
#     same-day coefficient by period [3.2]; sup-Wald with 5% trimming and the largest Wald
#     from 2015 on [5.1]; early period without 2010 (written down 11-30 before running) [6];
#     early period from 2012-01 or from the 10y beta break, and late period without 2022-2024
#     [6]; yearly GARCH decomposition averaged by period [6]; checks on the rise in beta:
#     without dy0, small shocks only, with s|s| [6]; beta by phase (2020-21, 2022-24, 2025,
#     2026) against the 2010s [6]; US credit spread with VIX [appendix B].
# =============================================================================

# ---- checks before running: R >= 4.1, packages, data file in the working directory ----
if (getRversion() < "4.1.0") stop("R 4.1 or later is needed (the code uses the |> pipe); it was run on R 4.5.1")
PKGS <- c("sandwich", "lmtest", "zoo", "urca", "tseries", "glmnet", "strucchange", "rugarch", "ggplot2", "vars")
miss <- PKGS[!vapply(PKGS, requireNamespace, logical(1), quietly = TRUE)]
if (length(miss)) stop("Install the missing packages first: install.packages(c(\"", paste(miss, collapse = "\", \""), "\"))")
if (packageVersion("ggplot2") < "3.4.0") stop("ggplot2 3.4.0 or later is needed (linewidth argument): install.packages(\"ggplot2\")")
if (!file.exists("Data_team15.csv"))
  stop("Data_team15.csv not found in ", getwd(), ". Set the working directory to the folder that holds this file and the csv.")

suppressPackageStartupMessages({
  library(sandwich); library(lmtest); library(zoo)
  library(urca); library(tseries); library(glmnet)
  library(strucchange); library(rugarch); library(ggplot2); library(vars)
})

# ---- 0. settings -----------------------------------------------------------------
set.seed(2026)
STAGE   <- 3                                       # all analyses (stages 1-2 alone are no longer supported)
L_NW    <- 9                                       # Newey-West lag: floor(4(T/100)^(2/9))
W       <- 1000                                    # rolling window (pairs)
STEP_H  <- 20                                      # heatmap / M3 refit step
START   <- as.Date("2010-01-04")
START10 <- as.Date("2012-05-31")                   # fut10 z-score available (outline 2-5)
DATA    <- "Data_team15.csv"
OUT     <- "output"
dir.create(file.path(OUT, "tables"),  recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(OUT, "figures"), recursive = TRUE, showWarnings = FALSE)
res <- list(settings = list(L_NW = L_NW, W = W, STEP_H = STEP_H, START = START, START10 = START10))

TARGETS <- list(k3 = c(dy = "kr3y", s = "us2y"), k10 = c(dy = "kr10y", s = "us10y"))
REPS    <- c(H1 = "abs_kr1y_gap", H2 = "fut3_cum", H3 = "vix")
PRED    <- c(H1 = "+", H2 = "+ (rising US yields)", H3 = "+")
CANDS   <- c("abs_kr1y_gap", "policy_gap",                                     # H1
             "fut3_cum", "fut10_cum", "fgn_share",                             # H2
             "vix", "baa_spread", "krw_chg20")                                 # H3
ROB_ONLY <- c("kr1y_gap", "fx_vol", "st_spread")                               # R7, R8 only
DUMMIES <- c("hol", "nous", "fomc_d", "mpc_d")

save_tab <- function(x, name) write.csv(x, file.path(OUT, "tables", paste0(name, ".csv")), row.names = FALSE)
save_fig <- function(p, name, w = 8, h = 5) ggsave(file.path(OUT, "figures", paste0(name, ".png")), p, width = w, height = h, dpi = 150)
zs <- function(x) (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)

# ---- 1. data: build s, dy, conditions (outline section 3) -------------------------
d <- read.csv(DATA, stringsAsFactors = FALSE)
d$date <- as.Date(d$date); d$next_mpc <- as.Date(d$next_mpc)
d <- d[order(d$date), ]

us <- d[d$us_open == 1, ]
kr <- d[d$kr_open == 1, ]
n  <- nrow(kr)
for (v in c("us2y", "us3y", "us5y", "us10y", "tp_kw", "tp_acm"))
  us[[paste0("d_", v)]] <- c(NA, 100 * diff(us[[v]]))
# NASDAQ is closed on a few US bond-market days (Good Friday, 2012-10-29, 2025-01-09):
# carry the last close, so the return is 0 that day and the move lands on the next day
nq_i <- cummax(seq_len(nrow(us)) * !is.na(us$nasdaq))
us$d_nq <- c(NA, 100 * diff(log(ifelse(nq_i > 0, us$nasdaq[pmax(nq_i, 1)], NA))))

A <- data.frame(date = kr$date[-n], date1 = kr$date[-1])
for (v in c("kr3y", "kr10y")) {
  A[[paste0("dy_", v)]]  <- 100 * diff(kr[[v]])              # dy(t+1), bp
  A[[paste0("dy0_", v)]] <- c(NA, 100 * diff(kr[[v]]))[-n]   # dy(t), bp
}

# shock s(t): sum of US daily changes on US days dated t <= d < t+1
lo <- findInterval(A$date - 1, us$date) + 1
hi <- findInterval(A$date1 - 1, us$date)
A$n_us <- pmax(hi - lo + 1, 0)
sum_us <- function(x) mapply(function(a, b) if (b >= a) sum(x[a:b]) else 0, lo, hi)
for (v in c("us2y", "us3y", "us5y", "us10y", "tp_kw", "tp_acm")) A[[paste0("s_", v)]] <- sum_us(us[[paste0("d_", v)]])
A$eq_ret <- sum_us(us$d_nq)                       # NASDAQ log return (%) over the same US days as s
A$fomc_d <- 1 * (sum_us(us$fomc_day) > 0)
A$mpc_d  <- kr$mpc_day[-1]
A$nous   <- 1 * (A$n_us == 0)
# first day after a Korean holiday: a weekday between t and t+1 that is not a trading day
A$hol <- mapply(function(a, b) { if (b - a <= 1) return(0); s <- seq(a + 1, b - 1, by = "day")
                                 1 * any(!format(s, "%u") %in% c("6", "7")) }, A$date, A$date1)

# value known at the Korean close on t: last non-NA value dated <= t-1 (US series)
known <- function(dates, x, lag_extra = 0) {
  ok <- !is.na(x); i <- findInterval(A$date - 1, dates[ok]) - lag_extra
  ifelse(i > 0, x[ok][pmax(i, 1)], NA)
}
roll_z <- function(x, w = 250) (x - rollapplyr(x, w, mean, fill = NA)) / rollapplyr(x, w, sd, fill = NA)
cum_z  <- function(x, w = 250) { cs <- cumsum(ifelse(is.na(x), 0, x)); cs[is.na(x)] <- NA; roll_z(cs, w) }

k <- kr[-n, ]
A$kr1y_gap     <- k$kr1y - k$base_rate
A$abs_kr1y_gap <- abs(A$kr1y_gap)
A$cd_gap       <- k$cd91 - k$base_rate
A$policy_gap   <- k$base_rate - known(us$date, us$effr, lag_extra = 1)   # EFFR published on d+1
A$days_to_mpc  <- mapply(function(t, nx) {
  in_data <- sum(kr$date > t & kr$date <= nx)
  last <- max(kr$date)
  if (nx <= last) return(in_data)
  extra <- seq(last + 1, nx, by = "day"); in_data + sum(!format(extra, "%u") %in% c("6", "7"))
}, A$date, k$next_mpc)
A$fut3_cum  <- cum_z(kr$fut3_net)[-n]
A$fut3_cum_120 <- cum_z(kr$fut3_net, 120)[-n]   # R12: z-window sensitivity (design v6)
A$fut3_cum_500 <- cum_z(kr$fut3_net, 500)[-n]
f10 <- kr$fut10_net; f10[kr$date < as.Date("2011-06-01")] <- NA
z10 <- rep(NA_real_, n); ok10 <- kr$date >= as.Date("2011-06-01"); z10[ok10] <- cum_z(f10[ok10])
A$fut10_cum <- z10[-n]
A$st_spread <- k$cd91 - known(d$date, d$us3m)
A$fgn_share <- k$fgn_share
A$vix       <- log(known(d$date, d$vix))
A$fx_vol    <- (rollapplyr(c(NA, diff(log(kr$krw_usd))), 20, sd, fill = NA) * sqrt(250))[-n]
A$vkospi    <- k$vkospi
A$usd_idx   <- known(d$date, d$usd_idx)
A$krw_chg20 <- (100 * c(rep(NA, 20), diff(log(kr$krw_usd), lag = 20)))[-n]   # 20-day log change, + = KRW weaker
A$baa_spread <- known(d$date, d$baa_spread)

# alignment checks (outline 3, appendix B)
i928 <- which(A$date1 == as.Date("2026-09-28"))
stopifnot(length(i928) == 1, A$n_us[i928] == 3, A$hol[i928] == 1,
          abs(A$s_us2y[i928] - 100 * (us$us2y[us$date == as.Date("2026-09-25")] -
                                        us$us2y[us$date == as.Date("2026-09-22")])) < 1e-8)
stopifnot(all(A$date1 > A$date), all(A$n_us >= 0), !anyNA(A$s_us2y[A$date >= START]), !anyNA(A$eq_ret[A$date >= START]))
res$alignment_case <- A[i928, c("date", "date1", "n_us", "s_us2y", "dy_kr3y")]

A_all <- A                                      # keeps 2009 for rolling transforms
A <- A[A$date >= START, ]
A$trend <- zs(as.numeric(A$date))
message("pairs: ", nrow(A), " (", min(A$date), " .. ", max(A$date1), ")")

# ---- helpers: HAC regression ------------------------------------------------------
V_nw  <- function(m) NeweyWest(m, lag = L_NW, prewhite = FALSE)
coefs <- function(m, V = V_nw(m)) {
  b <- coef(m); b <- b[!is.na(b)]                     # aliased terms (e.g. a dummy that is all 0 in a subsample)
  se <- sqrt(diag(V))[names(b)]; t <- b / se
  data.frame(term = names(b), est = b, se = se, t = t, p = 2 * pnorm(-abs(t)), row.names = NULL)
}
wald <- function(m, V, R, r = rep(0, nrow(R))) {          # H0: R b = r, HAC chi-square
  b <- coef(m)[colnames(R)]; Vs <- V[colnames(R), colnames(R)]
  dlt <- R %*% b - r; W <- as.numeric(t(dlt) %*% solve(R %*% Vs %*% t(R)) %*% dlt)
  c(W = W, df = nrow(R), p = pchisq(W, nrow(R), lower.tail = FALSE))
}

# data frame for one target with standardized conditions (over the rows used)
prep <- function(tg, conds = CANDS, shock = TARGETS[[tg]]["s"], from = START, filter = NULL) {
  D <- data.frame(date = A$date, dy = A[[paste0("dy_", TARGETS[[tg]]["dy"])]],
                  dy0 = A[[paste0("dy0_", TARGETS[[tg]]["dy"])]], s = A[[paste0("s_", shock)]],
                  A[, c(DUMMIES, "trend")])
  D$mon <- 1 * (D$s * A$eq_ret < 0)               # shock type: yields and stocks move in opposite directions
  D$smon <- D$s * D$mon
  D$eq   <- A$eq_ret                              # NASDAQ return over the same US days (N1 noise check)
  # FLAT (design v6, 3-1): the 2y moved more than the 10y in absolute terms over the same US days
  D$flat <- 1 * (abs(A$s_us2y) > abs(A$s_us10y))
  for (v in conds) D[[v]] <- A[[v]]
  D <- D[D$date >= from, ]
  if (!is.null(filter)) D <- D[filter(D), ]
  D <- D[complete.cases(D[, c("dy", "dy0", "s", conds)]), ]
  for (v in conds) D[[v]] <- zs(D[[v]])
  D$sp <- pmax(D$s, 0); D$sm <- pmin(D$s, 0)
  D
}
hyp_formula <- function(shocks = "s", conds = REPS, trend = TRUE, asym_f = FALSE, shock_type = TRUE) {
  inter <- as.vector(outer(shocks, conds, paste, sep = ":"))
  terms <- c(shocks, conds, inter, "dy0", DUMMIES)
  if (asym_f) {                     # H2 split: s+ and s- each interacted with fut3_cum
    terms <- c("sp", "sm", conds, paste0("s:", setdiff(conds, REPS["H2"])),
               paste0(c("sp", "sm"), ":", REPS["H2"]), "dy0", DUMMIES)
  }
  if (trend) terms <- c(terms, "trend", paste0(if (asym_f) "s" else shocks, ":trend"))
  if (shock_type) terms <- c(terms, "mon", paste0(if (asym_f) "s" else shocks, ":mon"))
  reformulate(terms, "dy")
}

# ---- 4-1. basics: descriptive statistics, unit roots (table 1, appendix A) --------
message("4-1 basics")
desc_vars <- c(dy_kr3y = "dy_kr3y", dy_kr10y = "dy_kr10y", s_us2y = "s_us2y", s_us10y = "s_us10y", eq_ret = "eq_ret",
               setNames(CANDS, CANDS), setNames(ROB_ONLY, ROB_ONLY))
desc <- do.call(rbind, lapply(names(desc_vars), function(v) { x <- A[[desc_vars[v]]]; x <- x[!is.na(x)]
  data.frame(variable = v, n = length(x), mean = mean(x), sd = sd(x), min = min(x), p25 = quantile(x, .25),
             median = median(x), p75 = quantile(x, .75), max = max(x),
             skew = mean((x - mean(x))^3) / sd(x)^3, kurt = mean((x - mean(x))^4) / sd(x)^4, row.names = NULL) }))
res$desc <- desc; save_tab(desc, "table1_descriptive")

ur_row <- function(name, x) {
  x <- x[!is.na(x)]
  adf <- ur.df(x, type = "drift", lags = 10, selectlags = "AIC")
  kp  <- suppressWarnings(kpss.test(x, null = "Level"))
  data.frame(series = name, n = length(x), adf_tau = adf@teststat[1], adf_cv5 = adf@cval[1, "5pct"],
             adf_reject = adf@teststat[1] < adf@cval[1, "5pct"], kpss = unname(kp$statistic),
             kpss_p = kp$p.value, kpss_reject = kp$p.value < 0.05)
}
ur <- rbind(
  ur_row("kr3y (level)", kr$kr3y[kr$date >= START]), ur_row("kr10y (level)", kr$kr10y[kr$date >= START]),
  ur_row("us2y (level)", us$us2y[us$date >= START]), ur_row("us10y (level)", us$us10y[us$date >= START]),
  ur_row("dy_kr3y", A$dy_kr3y), ur_row("dy_kr10y", A$dy_kr10y),
  ur_row("s_us2y", A$s_us2y), ur_row("s_us10y", A$s_us10y),
  do.call(rbind, lapply(c(CANDS, ROB_ONLY), function(v) ur_row(v, A[[v]]))))
# outline 4-1: a condition that looks I(1) (ADF does not reject AND KPSS rejects) is
# replaced by its 250-day rolling z-score (same detrending as the futures positions)
ur$I1 <- !ur$adf_reject & ur$kpss_reject
transformed <- intersect(ur$series[ur$I1], c(CANDS, ROB_ONLY))
for (v in transformed) {                      # rolling z on the full calendar (2009 included)
  A[[paste0(v, "_raw")]] <- A[[v]]
  A[[v]] <- roll_z(A_all[[v]])[match(A$date, A_all$date)]
}
ur$used_as <- ifelse(ur$series %in% transformed, "250-day rolling z", ifelse(ur$series %in% c(CANDS, ROB_ONLY), "level", ""))
res$unit_root <- ur; res$transformed <- transformed; save_tab(ur, "appendixA_unit_root")
message("  I(1) conditions transformed to 250-day z: ", paste(transformed, collapse = ", "))

# ---- 4-2. baseline model with asymmetry (table 2) ---------------------------------
message("4-2 baseline")
base <- list()
for (tg in names(TARGETS)) {
  D <- prep(tg, conds = character(0))
  m <- lm(dy ~ s + dy0 + hol + nous + fomc_d + mpc_d, D); V <- V_nw(m)
  ma <- lm(dy ~ sp + sm + dy0 + hol + nous + fomc_d + mpc_d, D); Va <- V_nw(ma)
  R <- matrix(c(1, -1), 1, dimnames = list(NULL, c("sp", "sm")))
  # same-day check: the US close-to-close change s(t) also covers Asian hours of Korean day t
  # (US yields are taken near 3:30 pm New York time), so part of it may already be in y_KR(t)
  msd <- lm(dy0 ~ s, D); csd <- coefs(msd, V_nw(msd))
  base[[tg]] <- list(model = m, coef = coefs(m, V), r2 = summary(m)$r.squared, n = nobs(m),
                     asym = coefs(ma, Va), asym_test = wald(ma, Va, R), same_day = csd)
}
tab2 <- do.call(rbind, lapply(names(base), function(tg) { b <- base[[tg]]
  cb <- b$coef; ca <- b$asym
  data.frame(target = tg, beta0 = cb$est[cb$term == "s"], t_beta0 = cb$t[cb$term == "s"],
             rho = cb$est[cb$term == "dy0"], t_rho = cb$t[cb$term == "dy0"], r2 = b$r2, n = b$n,
             beta_up = ca$est[ca$term == "sp"], beta_down = ca$est[ca$term == "sm"],
             wald_up_eq_down = b$asym_test["W"], p_up_eq_down = b$asym_test["p"],
             same_day_beta = b$same_day$est[b$same_day$term == "s"], same_day_t = b$same_day$t[b$same_day$term == "s"]) }))
res$baseline <- base; res$table2 <- tab2; save_tab(tab2, "table2_baseline")
# same-day coefficient by period (post-hoc check, paper 3.2): if the next-day beta grew only because
# more of the US move arrived after the Korean close, the same-day coefficient would have fallen
sd_period <- do.call(rbind, lapply(names(TARGETS), function(tg) {
  D <- prep(tg, conds = character(0)); D$late <- 1 * (D$date >= as.Date("2020-01-01"))
  one <- function(x) { m <- lm(dy0 ~ s, x); cf <- coefs(m, V_nw(m)); cf[cf$term == "s", c("est", "t")] }
  e <- one(D[D$late == 0, ]); l <- one(D[D$late == 1, ])
  m <- lm(dy0 ~ s * late, D); cf <- coefs(m, V_nw(m)); di <- cf[cf$term == "s:late", ]
  data.frame(target = tg, same_day_2010_2019 = e$est, t_2010_2019 = e$t, same_day_2020_2026 = l$est, t_2020_2026 = l$t,
             diff = di$est, t_diff = di$t, p_diff = di$p, row.names = NULL) }))
res$same_day_period <- sd_period; save_tab(sd_period, "table2c_same_day_by_period")
# checks on the rise in the next-day beta (post-hoc, added after review 12-15, paper section 6).
# One pooled regression per row: beta_2010_2019 = coef on s, beta_2020_2026 = s + s:late, t_diff = HAC t of s:late.
# baseline: controls as in eq. (1); without dy0: drop the same-day change, which overlaps part of s;
# small shocks: only days with |s| at or below the 90th percentile of |s| in 2010-2019;
# with s|s| term: a common term s*|s| absorbs a stronger response to large shocks.
beta_chk <- do.call(rbind, lapply(names(TARGETS), function(tg) {
  D <- prep(tg, conds = character(0)); D$late <- 1 * (D$date >= as.Date("2020-01-01")); D$sabs <- D$s * abs(D$s)
  q90 <- unname(quantile(abs(D$s[D$late == 0]), 0.9)); ctl <- paste(DUMMIES, collapse = " + ")
  specs <- list("baseline" = list(f = paste("dy ~ s * late + dy0 +", ctl), d = D),
                "without dy0" = list(f = paste("dy ~ s * late +", ctl), d = D),
                "small shocks (|s| <= 2010s 90th pct)" = list(f = paste("dy ~ s * late + dy0 +", ctl), d = D[abs(D$s) <= q90, ]),
                "with s|s| term" = list(f = paste("dy ~ s * late + sabs + dy0 +", ctl), d = D))
  do.call(rbind, lapply(names(specs), function(k) {
    m <- lm(as.formula(specs[[k]]$f), specs[[k]]$d); cf <- coefs(m, V_nw(m)); g <- function(v) cf[cf$term == v, ]
    data.frame(target = tg, check = k, n = nobs(m), beta_2010_2019 = g("s")$est, beta_2020_2026 = g("s")$est + g("s:late")$est,
               diff = g("s:late")$est, t_diff = g("s:late")$t, p_diff = g("s:late")$p, q90 = q90, row.names = NULL) })) }))
res$beta_checks <- beta_chk; save_tab(beta_chk, "table2d_beta_rise_checks")
# when was the next-day beta high? (post-hoc, added 12-15, paper section 6). One pooled regression per row
# set: own intercept and own coef on s for the 2010s, 2020-21, 2022-24, 2025 and 2026; diff = phase minus
# 2010s with HAC standard errors and a normal 95% interval; the 2010s start in 2010, 2011 or 2012.
PHASES <- c("2010s", "2020-2021", "2022-2024", "2025", "2026")
beta_ph <- do.call(rbind, lapply(names(TARGETS), function(tg) do.call(rbind, lapply(c(2010, 2011, 2012), function(y0) {
  D <- prep(tg, conds = character(0)); D$yr <- as.integer(format(D$date, "%Y")); D <- D[D$yr >= y0, ]
  D$ph <- cut(D$yr, c(0, 2019, 2021, 2024, 2025, 9999), labels = PHASES)
  m <- lm(as.formula(paste("dy ~ 0 + ph + s:ph + dy0 +", paste(DUMMIES, collapse = " + "))), D)
  V <- V_nw(m); cf <- coef(m); nm <- paste0("ph", PHASES, ":s"); stopifnot(nm %in% names(cf))
  d <- cf[nm] - cf[nm[1]]; se <- sqrt(pmax(0, diag(V)[nm] + V[nm[1], nm[1]] - 2 * V[nm, nm[1]])); se[1] <- NA
  data.frame(target = tg, start_2010s = y0, phase = PHASES, n = as.integer(table(D$ph)), beta = unname(cf[nm]),
             diff = unname(d), lo = unname(d - qnorm(0.975) * se), hi = unname(d + qnorm(0.975) * se),
             t = unname(d / se), p = unname(2 * pnorm(-abs(d / se))), row.names = NULL) }))))
res$beta_by_phase <- beta_ph; save_tab(beta_ph, "table2e_beta_by_phase")
# exogeneity check (Granger, the US equation of a VAR): do past Korean changes predict the US shock?
# s(t) on its own lags and lags of dy_KR. Lag 1 of dy0 is dy(t-1), which ends at the Korean close
# t-1, before any part of s(t); dy(t) itself is left out because it overlaps s(t) (same-day check).
lagk <- function(x, k) c(rep(NA, k), head(x, -k))
granger <- do.call(rbind, lapply(names(TARGETS), function(tg) do.call(rbind, lapply(c(1, 5, 10), function(p) {
  D <- prep(tg, conds = character(0)); stopifnot(nrow(D) == nrow(A))     # consecutive pairs, so row lags are pair lags
  for (k in seq_len(p)) { D[[paste0("s_l", k)]] <- lagk(D$s, k); D[[paste0("kr_l", k)]] <- lagk(D$dy0, k) }
  m <- lm(reformulate(c(paste0("s_l", 1:p), paste0("kr_l", 1:p)), "s"), D); V <- V_nw(m)
  m0 <- lm(reformulate(paste0("s_l", 1:p), "s"), D[complete.cases(D[, c("s", paste0("kr_l", 1:p))]), ])
  kr <- paste0("kr_l", 1:p); R <- diag(p); dimnames(R) <- list(NULL, kr); w <- wald(m, V, R)
  # does it matter for the spillover? baseline (1) with the same Korean lags added
  mb <- lm(reformulate(c("s", "dy0", DUMMIES, kr), "dy"), D); cb <- coefs(mb, V_nw(mb))
  data.frame(target = tg, lags = p, n = nobs(m), sum_kr = sum(coef(m)[kr]), W = w["W"], df = p, p = w["p"],
             dR2 = summary(m)$r.squared - summary(m0)$r.squared,
             beta0_base = coef(base[[tg]]$model)["s"], beta0_with_lags = cb$est[cb$term == "s"], row.names = NULL) }))))
res$granger <- granger; save_tab(granger, "granger_exogeneity")
# shock type (Hoek, Kamin & Yoldas 2022): growth-type (mon = 0) vs monetary-type (mon = 1) shocks
tab2b <- do.call(rbind, lapply(names(TARGETS), function(tg) {
  D <- prep(tg, conds = REPS)
  m <- lm(dy ~ s + mon + s:mon + dy0 + hol + nous + fomc_d + mpc_d, D); cf <- coefs(m)
  b <- coef(m); V <- V_nw(m); g <- setNames(rep(0, length(b)), names(b)); g[c("s", "s:mon")] <- 1
  data.frame(target = tg, share_mon = mean(D$mon[D$s != 0]), corr_mon_vix = cor(D$mon, D$vix),
             beta_growth = cf$est[cf$term == "s"], beta_monetary = sum(g * b),
             se_monetary = sqrt(as.numeric(t(g) %*% V %*% g)),
             diff = cf$est[cf$term == "s:mon"], t_diff = cf$t[cf$term == "s:mon"], p_diff = cf$p[cf$term == "s:mon"]) }))
res$table2b <- tab2b; save_tab(tab2b, "table2b_shock_type")

# ---- 4-3. hypothesis tests (table 3, figure 1) -------------------------------------
message("4-3 hypothesis tests")
hyp <- list()
for (tg in names(TARGETS)) {
  D <- prep(tg, conds = REPS)
  out <- list()
  for (tr in c(TRUE, FALSE)) {
    m  <- lm(hyp_formula(trend = tr), D); V <- V_nw(m)
    ma <- lm(hyp_formula(trend = tr, asym_f = TRUE), D); Va <- V_nw(ma)
    out[[if (tr) "trend" else "notrend"]] <- list(model = m, V = V, coef = coefs(m, V),
                                                  asym = ma, Va = Va, coef_asym = coefs(ma, Va),
                                                  r2 = summary(m)$r.squared, n = nobs(m))
  }
  # economic size: beta at the 20th / 80th percentile of each condition (others at mean, trend 0)
  mm <- out$trend; b <- coef(mm$model); V <- mm$V
  size <- do.call(rbind, lapply(names(REPS), function(h) { v <- REPS[h]; term <- paste0("s:", v)
    do.call(rbind, lapply(c(0.2, 0.8), function(q) { zq <- quantile(D[[v]], q)
      g <- setNames(rep(0, length(b)), names(b)); g["s"] <- 1; g[term] <- zq; g["s:mon"] <- mean(D$mon)
      est <- sum(g * b); se <- sqrt(as.numeric(t(g) %*% V %*% g))
      data.frame(target = tg, hyp = h, condition = v, quantile = q, z = zq, beta = est, lo = est - 1.96 * se, hi = est + 1.96 * se) })) }))
  # figure 1: quintile betas, b5 - b1 = 0
  quint <- do.call(rbind, lapply(names(REPS), function(h) { v <- REPS[h]
    Q <- cut(D[[v]], quantile(D[[v]], 0:5 / 5), include.lowest = TRUE, labels = paste0("q", 1:5))
    X <- data.frame(D, Q = Q)
    m <- lm(dy ~ 0 + Q + Q:s + dy0 + hol + nous + fomc_d + mpc_d + trend + s:trend, X); V <- V_nw(m)   # spec A (design v6): no mon
    cf <- coefs(m, V); bq <- cf[grepl("^Q.*:s$", cf$term), ]
    R <- matrix(0, 1, length(coef(m)), dimnames = list(NULL, names(coef(m)))); R[, "Qq5:s"] <- 1; R[, "Qq1:s"] <- -1
    wt <- wald(m, V, R)
    data.frame(target = tg, hyp = h, condition = v, quintile = 1:5, beta = bq$est, lo = bq$est - 1.96 * bq$se,
               hi = bq$est + 1.96 * bq$se, n = as.vector(table(Q)), p_q5_q1 = unname(wt["p"]), row.names = NULL) }))
  hyp[[tg]] <- list(fits = out, size = size, quint = quint)
}
# table 3: interaction rows, two-sided p, Holm over 6 tests (H1, H3 symmetric; H2 = beta+ from split model)
tab3 <- do.call(rbind, lapply(names(hyp), function(tg) do.call(rbind, lapply(c("trend", "notrend"), function(sp) {
  f <- hyp[[tg]]$fits[[sp]]
  rows <- rbind(f$coef[f$coef$term %in% c("s", paste0("s:", REPS[c("H1", "H3")]), paste0("s:", REPS["H2"]), "s:mon"), ],
                transform(f$coef_asym[f$coef_asym$term %in% paste0(c("sp", "sm"), ":", REPS["H2"]), ]))
  rows$target <- tg; rows$spec <- sp; rows }))))
tab3$hyp <- ifelse(grepl(REPS["H1"], tab3$term), "H1", ifelse(grepl(REPS["H2"], tab3$term), "H2",
           ifelse(grepl(REPS["H3"], tab3$term), "H3", "")))
tab3$predicted <- ifelse(tab3$term %in% c(paste0("s:", REPS[c("H1", "H3")]), paste0("sp:", REPS["H2"])),
                         c(H1 = "+", H2 = "+", H3 = "+")[tab3$hyp], "")
tab3$test6 <- tab3$term %in% c(paste0("s:", REPS[c("H1", "H3")]), paste0("sp:", REPS["H2"]))
tab3$p_holm <- NA
for (sp in c("trend", "notrend")) { i <- which(tab3$test6 & tab3$spec == sp); tab3$p_holm[i] <- p.adjust(tab3$p[i], "holm") }
res$hyp <- hyp; res$table3 <- tab3; save_tab(tab3, "table3_hypothesis")
size_all <- do.call(rbind, lapply(hyp, `[[`, "size")); res$econ_size <- size_all; save_tab(size_all, "table3b_economic_size")
quint_all <- do.call(rbind, lapply(hyp, `[[`, "quint")); res$quintiles <- quint_all; save_tab(quint_all, "figure1_quintiles")
quint_all$panel <- paste0(ifelse(quint_all$target == "k3", "KTB 3y <- UST 2y", "KTB 10y <- UST 10y"), " | ",
                          quint_all$hyp, ": ", quint_all$condition)
p1 <- ggplot(quint_all, aes(quintile, beta)) + geom_hline(yintercept = 0, colour = "grey70") +
  geom_pointrange(aes(ymin = lo, ymax = hi)) + facet_wrap(~ panel, ncol = 3) +
  labs(x = "Condition quintile (1 = lowest)", y = "Spillover coefficient", title = "Figure 1. Spillover by condition quintile (95% HAC bands)") +
  theme_minimal(base_size = 10)
save_fig(p1, "figure1_quintiles", 10, 6)

# correlation and VIF of the representatives (appendix)
Dr <- prep("k10", conds = REPS)
res$rep_cor <- cor(Dr[, REPS])
res$rep_vif <- sapply(REPS, function(v) 1 / (1 - summary(lm(reformulate(setdiff(REPS, v), v), Dr))$r.squared))

# ---- 4-3a. Part 1 of design v6 (design note v6 in docs/, 1-1..1-3) -----------
# Pre-registered model WITHOUT the shock-type control. Spec A = trend (#12), B = no trend
# (11-14 outline); C/D add mon (post hoc, robustness). Holm over the 6 tests within a spec;
# "significant" only if Holm < 0.05 in both A and B. Joint HAC Wald chi2(3) per maturity.
message("4-3a part 1 (specs A-D), joint Wald, collinearity")
SPECS <- data.frame(spec = c("A", "B", "C", "D"), trend = c(TRUE, FALSE, TRUE, FALSE), mon = c(FALSE, FALSE, TRUE, TRUE))
P1_TERMS <- c(H1 = paste0("s:", REPS[["H1"]]), H2 = paste0("sp:", REPS[["H2"]]), H3 = paste0("s:", REPS[["H3"]]))
fit_part1 <- function(D, trend, mon) {
  m  <- lm(hyp_formula(trend = trend, shock_type = mon), D); V <- V_nw(m)
  ma <- lm(hyp_formula(trend = trend, asym_f = TRUE, shock_type = mon), D); Va <- V_nw(ma)
  list(m = m, V = V, ma = ma, Va = Va, cf = coefs(m, V), cfa = coefs(ma, Va))
}
part1_rows <- function(f) {             # H1, H3 from the symmetric model, H2 = s+ x fut3 from the split model
  rbind(f$cf[f$cf$term %in% P1_TERMS[c("H1", "H3")], ], f$cfa[f$cfa$term == P1_TERMS["H2"], ])
}
p1_fits <- list(); p1 <- list(); jw <- list()
for (tg in names(TARGETS)) {
  D <- prep(tg, conds = REPS)
  for (k in seq_len(nrow(SPECS))) {
    sp <- SPECS[k, ]; f <- fit_part1(D, sp$trend, sp$mon); p1_fits[[paste(tg, sp$spec)]] <- f
    r <- part1_rows(f); r$hyp <- names(P1_TERMS)[match(r$term, P1_TERMS)]
    p1[[length(p1) + 1]] <- data.frame(target = tg, spec = sp$spec, trend = sp$trend, mon = sp$mon, r, n = nobs(f$m), row.names = NULL)
    # joint Wald in the split model: all three pre-registered interactions = 0
    R <- matrix(0, 3, length(coef(f$ma)), dimnames = list(NULL, names(coef(f$ma))))
    # lm names s x condition "condition:s" in the split model (s first appears after the conditions)
    cname <- function(tm) { cn <- names(coef(f$ma)); if (tm %in% cn) tm else paste(rev(strsplit(tm, ":")[[1]]), collapse = ":") }
    for (j in 1:3) R[j, cname(unname(P1_TERMS[j]))] <- 1
    wj <- wald(f$ma, f$Va, R)
    # H2 mechanism check (part 2, item 1): s+ x fut3 = s- x fut3 in the split model
    R2 <- matrix(0, 1, length(coef(f$ma)), dimnames = list(NULL, names(coef(f$ma))))
    R2[1, P1_TERMS["H2"]] <- 1; R2[1, paste0("sm:", REPS[["H2"]])] <- -1
    w2 <- wald(f$ma, f$Va, R2)
    jw[[length(jw) + 1]] <- data.frame(target = tg, spec = sp$spec, joint_W = wj["W"], joint_df = wj["df"], joint_p = wj["p"],
                                       h2_up_eq_down_W = w2["W"], h2_up_eq_down_p = w2["p"], row.names = NULL)
  }
}
tab_p1 <- do.call(rbind, p1)
tab_p1$predicted <- "+"
tab_p1$p_holm <- ave(tab_p1$p, tab_p1$spec, FUN = function(p) p.adjust(p, "holm"))
vd <- function(tg, h) { a <- tab_p1$p_holm[tab_p1$target == tg & tab_p1$hyp == h & tab_p1$spec == "A"]
  b <- tab_p1$p_holm[tab_p1$target == tg & tab_p1$hyp == h & tab_p1$spec == "B"]
  e <- tab_p1$est[tab_p1$target == tg & tab_p1$hyp == h & tab_p1$spec == "A"]
  if (a < 0.05 && b < 0.05) paste0("significant (", ifelse(e > 0, "predicted", "opposite"), " sign)")
  else if (a < 0.05 || b < 0.05) "spec-dependent" else "not rejected" }
p1_verdict <- do.call(rbind, lapply(names(TARGETS), function(tg) data.frame(target = tg, hyp = names(P1_TERMS),
  verdict = sapply(names(P1_TERMS), function(h) vd(tg, h)), row.names = NULL)))
tab_jw <- do.call(rbind, jw)
tab_jw$joint_p_holm <- ave(tab_jw$joint_p, tab_jw$spec, FUN = function(p) p.adjust(p, "holm"))   # 2 maturities
res$part1 <- list(table = tab_p1, verdict = p1_verdict, joint_wald = tab_jw, specs = SPECS)
save_tab(tab_p1, "table3a_part1"); save_tab(p1_verdict, "table3a_part1_verdict"); save_tab(tab_jw, "table3c_joint_wald")

# part 2, item 6 (post hoc): does s x VIX weaken under mon because s x VIX and s x mon overlap?
coll <- do.call(rbind, lapply(names(TARGETS), function(tg) {
  fA <- p1_fits[[paste(tg, "A")]]; fC <- p1_fits[[paste(tg, "C")]]; X <- model.matrix(fC$m)
  vt <- P1_TERMS[["H3"]]; vif1 <- function(v) 1 / (1 - summary(lm(X[, v] ~ X[, setdiff(colnames(X), c("(Intercept)", v))]))$r.squared)
  data.frame(target = tg, corr_svix_smon = cor(X[, vt], X[, "s:mon"]), corr_mon_vix = cor(X[, "mon"], X[, REPS[["H3"]]]),
             vif_svix_A = { XA <- model.matrix(fA$m); 1 / (1 - summary(lm(XA[, vt] ~ XA[, setdiff(colnames(XA), c("(Intercept)", vt))]))$r.squared) },
             vif_svix_C = vif1(vt), vif_smon_C = vif1("s:mon"),
             se_svix_A = fA$cf$se[fA$cf$term == vt], se_svix_C = fC$cf$se[fC$cf$term == vt],
             est_svix_A = fA$cf$est[fA$cf$term == vt], est_svix_C = fC$cf$est[fC$cf$term == vt], row.names = NULL) }))
res$part2_collinearity <- coll; save_tab(coll, "table3d_collinearity")

# economic size per 10 bp US shock (design v6, 4-1): conditions in s.d. units (they are z-scored)
econ10 <- do.call(rbind, lapply(names(TARGETS), function(tg) {
  fA <- p1_fits[[paste(tg, "A")]]; r <- part1_rows(fA); b2 <- tab2b[tab2b$target == tg, ]
  D <- prep(tg, conds = character(0))
  rbind(data.frame(target = tg, item = "baseline: 10 bp US shock", bp = 10 * tab2[tab2$target == tg, "beta0"]),
        data.frame(target = tg, item = paste0("change per +1 s.d. of ", names(P1_TERMS)[match(r$term, P1_TERMS)], " (spec A)"), bp = 10 * r$est),
        data.frame(target = tg, item = c("growth-type day (mon = 0)", "monetary-type day (mon = 1)"),
                   bp = 10 * c(b2$beta_growth, b2$beta_monetary)),
        data.frame(target = tg, item = "s.d. of daily KTB change", bp = sd(D$dy)), row.names = NULL) }))
res$econ10 <- econ10; save_tab(econ10, "table3e_econ_10bp")

# ---- Part 3 OLS pieces (design v6, 3-2): N2 FLAT, N1 noise check -------------------
message("part 3: N2 (FLAT), N1 noise check")
part3_ols <- do.call(rbind, lapply(names(TARGETS), function(tg) {
  D <- prep(tg, conds = character(0))
  m2 <- lm(dy ~ s + flat + s:flat + dy0 + hol + nous + fomc_d + mpc_d, D); c2 <- coefs(m2)
  Dn <- D[abs(D$eq) >= 0.1, ]                                    # drop days with |NASDAQ| < 0.1%
  m1 <- lm(dy ~ s + mon + s:mon + dy0 + hol + nous + fomc_d + mpc_d, Dn); c1 <- coefs(m1)
  rbind(data.frame(target = tg, test = "N2", term = "s:flat", est = c2$est[c2$term == "s:flat"], se = c2$se[c2$term == "s:flat"],
                   t = c2$t[c2$term == "s:flat"], p_one = pnorm(-c2$t[c2$term == "s:flat"]), p_two = c2$p[c2$term == "s:flat"],
                   share = mean(D$flat[D$s != 0]), corr_with_mon = cor(D$flat, D$mon), n = nobs(m2)),
        data.frame(target = tg, test = "N1 noise check (|NASDAQ| >= 0.1%)", term = "s:mon", est = c1$est[c1$term == "s:mon"],
                   se = c1$se[c1$term == "s:mon"], t = c1$t[c1$term == "s:mon"], p_one = NA, p_two = c1$p[c1$term == "s:mon"],
                   share = mean(Dn$mon[Dn$s != 0]), corr_with_mon = NA, n = nobs(m1)), row.names = NULL) }))
res$part3_ols <- part3_ols; save_tab(part3_ols, "table8a_part3_ols")

# ---- 4-4. LASSO / Elastic Net (full sample, figure 2) ------------------------------
# unpenalized: s, dy0, dummies, mon, s x mon (and trend, s x trend); penalized: s x condition.
# Full-sample fits keep the trend like the hypothesis model; rolling forecasts drop it like M1/M2.
lasso_design <- function(D, trend = TRUE) {
  inter <- sapply(CANDS, function(v) D$s * D[[v]]); colnames(inter) <- paste0("s:", CANDS)
  ctrl <- cbind(s = D$s, dy0 = D$dy0, as.matrix(D[, DUMMIES]), mon = D$mon, "s:mon" = D$smon)
  if (trend) ctrl <- cbind(ctrl, trend = D$trend, "s:trend" = D$s * D$trend)
  X <- cbind(ctrl, as.matrix(D[, CANDS]), inter)
  pf <- c(rep(0, ncol(X) - length(CANDS)), rep(1, length(CANDS)))
  list(X = X, pf = pf)
}
bic_fit <- function(X, y, pf, alpha) {
  f <- glmnet(X, y, alpha = alpha, penalty.factor = pf, standardize = FALSE)
  rss <- colSums((y - predict(f, X))^2); Tn <- length(y)
  bic <- Tn * log(rss / Tn) + f$df * log(Tn); j <- which.min(bic)
  list(fit = f, lambda = f$lambda[j], beta = as.matrix(coef(f, s = f$lambda[j]))[, 1], bic = bic[j])
}
message("4-4 LASSO")
lasso <- list()
for (tg in names(TARGETS)) {
  D <- prep(tg, conds = CANDS, from = START10); L <- lasso_design(D)
  la <- bic_fit(L$X, D$dy, L$pf, 1); en <- bic_fit(L$X, D$dy, L$pf, 0.5)
  inter <- paste0("s:", CANDS)
  lasso[[tg]] <- list(n = nrow(D), p = ncol(L$X), lasso = la, enet = en,
                      selected = data.frame(target = tg, interaction = inter, lasso = la$beta[inter], enet = en$beta[inter], row.names = NULL))
}
tab_l <- do.call(rbind, lapply(lasso, `[[`, "selected")); res$lasso <- lasso; res$table_lasso <- tab_l; save_tab(tab_l, "table4_lasso")

if (STAGE >= 2) {
  message("  figure 2: rolling selection heatmap")
  heat <- list()
  for (tg in names(TARGETS)) {
    D <- prep(tg, conds = CANDS, from = START10); L <- lasso_design(D)
    ends <- seq(W, nrow(D), by = STEP_H)
    sel <- t(sapply(ends, function(e) { i <- (e - W + 1):e
      Xi <- L$X[i, ]; ci <- (ncol(Xi) - 2 * length(CANDS) + 1):(ncol(Xi) - length(CANDS))   # re-standardize conditions in window
      cz <- scale(Xi[, ci]); Xi[, ci] <- cz; Xi[, paste0("s:", CANDS)] <- Xi[, "s"] * cz
      b <- bic_fit(Xi, D$dy[i], L$pf, 1)$beta; 1 * (b[paste0("s:", CANDS)] != 0) }))
    heat[[tg]] <- data.frame(target = tg, end = rep(D$date[ends], length(CANDS)),
                             interaction = rep(CANDS, each = length(ends)), selected = as.vector(sel))
  }
  heat_all <- do.call(rbind, heat)
  freq <- aggregate(selected ~ target + interaction, heat_all, mean)
  res$heatmap <- heat_all; res$heat_freq <- freq; save_tab(freq, "figure2_selection_frequency")
  heat_all$interaction <- factor(heat_all$interaction, levels = rev(CANDS))
  heat_all$target <- factor(ifelse(heat_all$target == "k3", "KTB 3y <- UST 2y", "KTB 10y <- UST 10y"),
                            levels = c("KTB 3y <- UST 2y", "KTB 10y <- UST 10y"))
  p2 <- ggplot(heat_all, aes(end, interaction, fill = factor(selected))) + geom_tile(width = 30) + facet_wrap(~ target) +
    scale_fill_manual(values = c("0" = "grey92", "1" = "grey25"), labels = c("not selected", "selected"), name = NULL) +
    labs(x = "Window end (1,000-day rolling, step 20)", y = "s x condition", title = "Figure 2. Rolling LASSO selection (BIC)") +
    theme_minimal(base_size = 10)
  save_fig(p2, "figure2_heatmap", 10, 5)
}

# ---- 4-5. out-of-sample (table 5, figure 3) ----------------------------------------
message("4-5 out-of-sample")
# Clark-West: f = e1^2 - (e2^2 - (yhat1 - yhat2)^2); one-sided, HAC t
clark_west <- function(y, f1, f2) {
  adj <- (y - f1)^2 - ((y - f2)^2 - (f1 - f2)^2); m <- lm(adj ~ 1)
  t <- coef(m) / sqrt(V_nw(m)[1, 1]); c(t = unname(t), p = pnorm(-t))
}
# Giacomini-White with squared loss: unconditional (HAC t) and conditional, h = (1, d(t-1))
gw_sq <- function(y, f1, f2) {
  dl <- (y - f1)^2 - (y - f2)^2; m <- lm(dl ~ 1); tu <- coef(m) / sqrt(V_nw(m)[1, 1])
  h <- cbind(1, c(NA, head(dl, -1))); Z <- (h * dl)[-1, ]; Tn <- nrow(Z)
  zbar <- colMeans(Z); Om <- crossprod(Z) / Tn             # tau = 1: no HAC needed (Giacomini-White 2006)
  stat <- Tn * as.numeric(t(zbar) %*% solve(Om) %*% zbar)
  tu <- unname(tu)
  c(t_uncond = tu, p_uncond = 2 * pnorm(-abs(tu)), chi2_cond = stat, p_cond = pchisq(stat, 2, lower.tail = FALSE))
}
# course code: gwtest.R (absolute loss) and dmwtest.R, copied so the file stays self-contained
gw.test <- function(x, y, p, T, tau, method = c("HAC", "NeweyWest", "Andrews", "LumleyHeagerty"),
                    alternative = c("two.sided", "less", "greater")) {
  alternative <- match.arg(alternative); l1 <- abs(x - p); l2 <- abs(y - p); dif <- l1 - l2
  mod <- lm(dif ~ 0 + rep(1, length(dif)))
  STATISTIC <- summary(mod)$coefficients[1, 3]            # tau = 1 branch of the course function
  PVAL <- switch(alternative, two.sided = 2 * pnorm(-abs(STATISTIC)), less = pnorm(STATISTIC),
                 greater = pnorm(STATISTIC, lower.tail = FALSE))
  list(statistic = STATISTIC, p.value = PVAL)
}
dmwtest <- function(real, f1, f2) {
  se1 <- (real - f1)^2; se2 <- (real - f2)^2; dt <- se1 - se2; nf <- length(real)
  e <- dt - mean(dt); s0 <- sum(e^2) / nf; q <- round(nf^(1 / 3)); s2 <- 0
  for (L in seq_len(q)) s2 <- s2 + (1 - L / (q + 1)) * sum(e[(L + 1):nf] * e[1:(nf - L)]) / nf
  DMW <- sqrt(nf) * mean(dt) / sqrt(s0 + 2 * s2)
  c(DMW = DMW, p = 2 * pnorm(-abs(DMW)), mse1 = mean(se1), mse2 = mean(se2))
}
# rolling forecasts: window = previous W pairs (their outcomes are known at the Korean close on t)
# design v6: M1 = baseline without mon; M2 (= M2' in the design) adds the 3 conditions, no mon;
# M4 = M1 + mon, s x mon (N5 vs M1, N7 vs M2)
roll_ols <- function(D, conds, extra = character(0)) {
  base_cols <- c("s", "dy0", DUMMIES, extra); fc <- rep(NA_real_, nrow(D))
  for (i in (W + 1):nrow(D)) {
    w <- (i - W):(i - 1)
    if (length(conds)) { Zw <- as.matrix(D[w, conds, drop = FALSE]); mu <- colMeans(Zw); sdv <- apply(Zw, 2, sd) }
    mk <- function(r) { X <- cbind(1, as.matrix(D[r, base_cols]))
      if (length(conds)) { Z <- sweep(sweep(as.matrix(D[r, conds, drop = FALSE]), 2, mu), 2, sdv, "/"); X <- cbind(X, Z, D$s[r] * Z) }
      X }
    Xw <- mk(w); b <- lm.fit(Xw, D$dy[w])$coefficients; b[is.na(b)] <- 0
    fc[i] <- sum(mk(i) * b)
  }
  fc
}
roll_lasso <- function(D) {
  L <- lasso_design(D, trend = FALSE); fc <- rep(NA_real_, nrow(D)); ci <- match(CANDS, colnames(L$X))
  refit <- seq(W + 1, nrow(D), by = STEP_H)
  for (r in refit) {
    w <- (r - W):(r - 1); Xw <- L$X[w, ]
    mu <- colMeans(Xw[, ci]); sdv <- apply(Xw[, ci], 2, sd)
    stdz <- function(X) { Z <- sweep(sweep(X[, ci, drop = FALSE], 2, mu), 2, sdv, "/")
      X[, ci] <- Z; X[, paste0("s:", CANDS)] <- X[, "s"] * Z; X }
    b <- bic_fit(stdz(Xw), D$dy[w], L$pf, 1)$beta
    for (i in r:min(r + STEP_H - 1, nrow(D))) fc[i] <- sum(c(1, stdz(L$X[i, , drop = FALSE])) * b)
  }
  fc
}
oos_stats <- function(y, f1, f2) {
  e1 <- y - f1; e2 <- y - f2; nz <- y != 0
  c(n = length(y), msfe1 = mean(e1^2), msfe2 = mean(e2^2), mafe1 = mean(abs(e1)), mafe2 = mean(abs(e2)),
    hit1 = if (all(f1 == 0)) NA else mean(sign(f1[nz]) == sign(y[nz])),   # M0 has no direction
    hit2 = mean(sign(f2[nz]) == sign(y[nz])),
    r2_oos = 1 - sum(e2^2) / sum(e1^2))
}
oos <- list()
for (tg in names(TARGETS)) {
  D <- prep(tg, conds = REPS)
  f0 <- rep(0, nrow(D)); f1 <- roll_ols(D, character(0)); f2 <- roll_ols(D, unname(REPS))
  f4 <- roll_ols(D, character(0), extra = c("mon", "smon"))
  ok <- !is.na(f1)
  y <- D$dy[ok]
  cmp <- rbind(
    data.frame(target = tg, comparison = "M1 vs M0", t(oos_stats(y, f0[ok], f1[ok])), cw_t = NA, cw_p = NA,
               t(gw_sq(y, f0[ok], f1[ok])), gw_course_p = gw.test(f0[ok], f1[ok], y, T = length(y), tau = 1)$p.value, dm_p = NA),
    data.frame(target = tg, comparison = "M2 vs M1", t(oos_stats(y, f1[ok], f2[ok])), t(setNames(clark_west(y, f1[ok], f2[ok]), c("cw_t", "cw_p"))),
               t(gw_sq(y, f1[ok], f2[ok])), gw_course_p = gw.test(f1[ok], f2[ok], y, T = length(y), tau = 1)$p.value, dm_p = NA),
    data.frame(target = tg, comparison = "M4 vs M1 (N5)", t(oos_stats(y, f1[ok], f4[ok])), t(setNames(clark_west(y, f1[ok], f4[ok]), c("cw_t", "cw_p"))),
               t(gw_sq(y, f1[ok], f4[ok])), gw_course_p = gw.test(f1[ok], f4[ok], y, T = length(y), tau = 1)$p.value, dm_p = NA),
    data.frame(target = tg, comparison = "M4 vs M2 (N7, non-nested)", t(oos_stats(y, f2[ok], f4[ok])), cw_t = NA, cw_p = NA,
               t(gw_sq(y, f2[ok], f4[ok])), gw_course_p = gw.test(f2[ok], f4[ok], y, T = length(y), tau = 1)$p.value,
               dm_p = dmwtest(y, f2[ok], f4[ok])["p"]))
  fc <- data.frame(date = D$date, dy = D$dy, M0 = f0, M1 = f1, M2 = f2, M4 = f4)
  if (STAGE >= 2) {
    D3 <- prep(tg, conds = CANDS, from = START10)
    f3 <- roll_lasso(D3)
    fc <- merge(fc, data.frame(date = D3$date, M3 = f3), by = "date", all.x = TRUE)
    ok3 <- !is.na(fc$M3) & !is.na(fc$M2)
    y3 <- fc$dy[ok3]; dm <- dmwtest(y3, fc$M2[ok3], fc$M3[ok3])
    cmp <- rbind(cmp,
      data.frame(target = tg, comparison = "M3 vs M1", t(oos_stats(y3, fc$M1[ok3], fc$M3[ok3])),
                 t(setNames(clark_west(y3, fc$M1[ok3], fc$M3[ok3]), c("cw_t", "cw_p"))), t(gw_sq(y3, fc$M1[ok3], fc$M3[ok3])),
                 gw_course_p = gw.test(fc$M1[ok3], fc$M3[ok3], y3, T = length(y3), tau = 1)$p.value, dm_p = NA),
      data.frame(target = tg, comparison = "M3 vs M2 (non-nested)", t(oos_stats(y3, fc$M2[ok3], fc$M3[ok3])), cw_t = NA, cw_p = NA,
                 t(gw_sq(y3, fc$M2[ok3], fc$M3[ok3])), gw_course_p = gw.test(fc$M2[ok3], fc$M3[ok3], y3, T = length(y3), tau = 1)$p.value,
                 dm_p = dm["p"]))
  }
  oos[[tg]] <- list(forecasts = fc, compare = cmp, first_forecast = min(fc$date[!is.na(fc$M1)]))
}
tab5 <- do.call(rbind, lapply(oos, `[[`, "compare")); res$oos <- oos; res$table5 <- tab5; save_tab(tab5, "table5_oos")
cum <- do.call(rbind, lapply(names(oos), function(tg) { f <- oos[[tg]]$forecasts; f <- f[!is.na(f$M1), ]
  data.frame(target = ifelse(tg == "k3", "KTB 3y", "KTB 10y"), date = f$date, cum = cumsum((f$dy - f$M1)^2 - (f$dy - f$M2)^2)) }))
p3 <- ggplot(cum, aes(date, cum)) + geom_hline(yintercept = 0, colour = "grey70") + geom_line() + facet_wrap(~ target, scales = "free_y") +
  labs(x = NULL, y = "Cumulative (e1^2 - e2^2), bp^2", title = "Figure 3. Cumulative squared-error gain of M2 over M1 (rising = M2 better)") +
  theme_minimal(base_size = 10)
save_fig(p3, "figure3_cumulative_loss", 10, 4)

# ---- 4-7. diagnostics -------------------------------------------------------------
# design v6: diagnostics and robustness use the part 1 main model (spec A: trend, no mon)
# (columns eq1_* add the same diagnostics for the baseline eq. (1) residuals)
hyp_A <- function(...) hyp_formula(..., shock_type = FALSE)
message("4-7 diagnostics")
arch_lm <- function(e, q = 5) { e2 <- e^2; X <- embed(e2, q + 1); m <- lm(X[, 1] ~ X[, -1])
  stat <- nrow(X) * summary(m)$r.squared; c(stat = stat, p = pchisq(stat, q, lower.tail = FALSE)) }
diag <- do.call(rbind, lapply(names(TARGETS), function(tg) {
  e <- residuals(p1_fits[[paste(tg, "A")]]$m)
  lb <- Box.test(e, lag = 10, type = "Ljung-Box"); ar <- arch_lm(e)
  D <- prep(tg, conds = REPS); cut99 <- quantile(abs(D$s), 0.99)
  m_inf <- lm(hyp_A(), D[abs(D$s) <= cut99, ]); ci <- coefs(m_inf)
  vif <- sapply(REPS, function(v) 1 / (1 - summary(lm(reformulate(setdiff(REPS, v), v), D))$r.squared))
  # eq. (1) residuals (main-text model): the paper's section 6 and table A3 report these
  u1 <- residuals(base[[tg]]$model); lb1 <- Box.test(u1, lag = 10, type = "Ljung-Box"); ar1 <- arch_lm(u1)
  data.frame(target = tg, ljung_box_q10 = unname(lb$statistic), lb_p = lb$p.value, arch_lm5 = ar["stat"], arch_p = ar["p"],
             eq1_lb_q10 = unname(lb1$statistic), eq1_lb_p = lb1$p.value, eq1_arch_lm5 = ar1["stat"], eq1_arch_p = ar1["p"],
             t(setNames(ci$est[ci$term %in% paste0("s:", REPS)], paste0("drop_top1pct_", names(REPS)))),
             t(setNames(vif, paste0("vif_", names(REPS)))), row.names = NULL) }))
res$diagnostics <- diag; save_tab(diag, "diagnostics")
# Ljung-Box significant -> outline says add a second lag of dy; report that model too
lag2 <- lapply(names(TARGETS), function(tg) {
  D <- prep(tg, conds = REPS); D$dy0b <- c(NA, head(D$dy0, -1))
  m <- lm(update(hyp_A(), . ~ . + dy0b), D); cf <- coefs(m); cf$target <- tg; cf[cf$term %in% paste0("s:", REPS), ] })
res$lag2 <- do.call(rbind, lag2)

# ---- 4-6. robustness (table 6, appendix D) -----------------------------------------
if (STAGE >= 2) {
  message("4-6 robustness")
  pick <- function(m, label, tg, terms = paste0("s:", REPS)) { cf <- coefs(m); cf <- cf[cf$term %in% terms, ]
    if (nrow(cf)) { cf$check <- label; cf$target <- tg }; cf }
  rob <- list()
  for (tg in names(TARGETS)) {
    # R1: alternative shock maturities
    for (sh in c("us3y", "us5y", "us10y", "us2y")) if (sh != TARGETS[[tg]]["s"])
      rob[[length(rob) + 1]] <- pick(lm(hyp_A(), prep(tg, REPS, shock = sh)), paste0("R1 shock ", sh), tg)
    # R3: drop pairs within 3 Korean trading days of an FOMC shock
    fom <- which(A$fomc_d == 1); near <- unique(unlist(lapply(fom, function(i) (i - 3):(i + 3))))
    keep_dates <- A$date[-near[near >= 1 & near <= nrow(A)]]
    rob[[length(rob) + 1]] <- pick(lm(hyp_A(), prep(tg, REPS, filter = function(D) D$date %in% keep_dates)), "R3 drop FOMC +-3 days", tg)
    # R4: split samples
    rob[[length(rob) + 1]] <- pick(lm(hyp_A(trend = FALSE), prep(tg, REPS, filter = function(D) D$date < as.Date("2020-01-01"))), "R4 2010-2019", tg)
    rob[[length(rob) + 1]] <- pick(lm(hyp_A(trend = FALSE), prep(tg, REPS, filter = function(D) D$date >= as.Date("2020-01-01"))), "R4 2020-2026", tg)
    # R5: winsorize dy, dy0, s at 1% / 99%
    D <- prep(tg, REPS); wz <- function(x) { q <- quantile(x, c(.01, .99)); pmin(pmax(x, q[1]), q[2]) }
    D$dy <- wz(D$dy); D$dy0 <- wz(D$dy0); D$s <- wz(D$s)
    rob[[length(rob) + 1]] <- pick(lm(hyp_A(), D), "R5 winsorized 1%", tg)
    # R6: conditions as 5-day averages (up to t)
    A5 <- A; for (v in REPS) A5[[v]] <- rollapplyr(A[[v]], 5, mean, fill = NA)
    Atmp <- A; A <- A5; D6 <- prep(tg, REPS); A <- Atmp
    rob[[length(rob) + 1]] <- pick(lm(hyp_A(), D6), "R6 5-day average conditions", tg)
    # R7: signed kr1y_gap for H1; fx_vol for H3
    alt <- c(H1 = "kr1y_gap", H2 = REPS[["H2"]], H3 = "fx_vol")
    rob[[length(rob) + 1]] <- pick(lm(hyp_A(conds = alt), prep(tg, alt)), "R7 signed gap, fx_vol", tg, paste0("s:", alt))
    # R8: st_spread replaces fut3_cum
    alt8 <- c(H1 = REPS[["H1"]], H2 = "st_spread", H3 = REPS[["H3"]])
    rob[[length(rob) + 1]] <- pick(lm(hyp_A(conds = alt8), prep(tg, alt8)), "R8 st_spread for H2", tg, paste0("s:", alt8))
    # R9 (outline 2-5): hypothesis model on the 2012-05-31 sample
    rob[[length(rob) + 1]] <- pick(lm(hyp_A(), prep(tg, REPS, from = START10)), "R9 sample from 2012-05-31", tg)
    # R10: nonlinearity in shock size. Is a condition effect only "large shocks pass through differently"?
    D <- prep(tg, REPS); D$abs_s <- abs(D$s)
    rob[[length(rob) + 1]] <- pick(lm(update(hyp_A(), . ~ . + abs_s + s:abs_s), D), "R10 add s x |s|", tg,
                                   c(paste0("s:", REPS), "s:abs_s"))
    rob[[length(rob) + 1]] <- pick(lm(update(hyp_A(asym_f = TRUE), . ~ . + abs_s + s:abs_s), D), "R10 add s x |s|", tg,
                                   paste0(c("sp", "sm"), ":", REPS["H2"]))
    # R11: year-specific spillover (year dummies and s x year replace trend and s x trend).
    # Identifies the condition effects from day-to-day variation within each year only.
    D$yr <- factor(format(D$date, "%Y"))
    rob[[length(rob) + 1]] <- pick(lm(update(hyp_A(trend = FALSE), . ~ . + yr + s:yr), D), "R11 within-year (s x year)", tg)
    rob[[length(rob) + 1]] <- pick(lm(update(hyp_A(trend = FALSE, asym_f = TRUE), . ~ . + yr + s:yr), D),
                                   "R11 within-year (s x year)", tg, paste0(c("sp", "sm"), ":", REPS["H2"]))
  }
  # R2: 10y shock split into expectations (s - s_tp) and term premium (s_tp), KW and ACM
  for (tp in c("tp_kw", "tp_acm")) {
    D <- prep("k10", REPS); D$s_tp <- A[[paste0("s_", tp)]][match(D$date, A$date)]; D$s_exp <- D$s - D$s_tp
    m <- lm(hyp_A(shocks = c("s_exp", "s_tp"), trend = FALSE), D)
    rob[[length(rob) + 1]] <- pick(m, paste0("R2 split by ", tp), "k10", c("s_exp", "s_tp", as.vector(outer(c("s_exp", "s_tp"), REPS, paste, sep = ":"))))
  }
  rob_tab <- do.call(rbind, rob); res$robustness <- rob_tab; save_tab(rob_tab, "table6_robustness")

  # R12 (design v6): fut3 z-score window 120 / 500 days instead of 250, part 1 specs A and B (no mon)
  r12 <- list()
  for (tg in names(TARGETS)) for (zw in c("120", "500")) {
    Atmp <- A; A$fut3_cum <- A[[paste0("fut3_cum_", zw)]]; D12 <- prep(tg, conds = REPS); A <- Atmp
    for (k in 1:2) { sp <- SPECS[k, ]; r <- part1_rows(fit_part1(D12, sp$trend, FALSE))
      r12[[length(r12) + 1]] <- data.frame(target = tg, z_window = zw, spec = sp$spec, r,
                                           hyp = names(P1_TERMS)[match(r$term, P1_TERMS)], n = nrow(D12), from = min(D12$date), row.names = NULL) }
  }
  r12 <- do.call(rbind, r12)
  r12$p_holm <- ave(r12$p, paste(r12$z_window, r12$spec), FUN = function(p) p.adjust(p, "holm"))
  res$r12 <- r12; save_tab(r12, "table6b_r12_zwindow")

  # R13 (exploratory, added 11-24 after the main results): each remaining daily candidate added
  # to the three representative conditions as a fourth s x condition term, specs A and B (no mon).
  # Holm over 6 candidates x 2 maturities within each spec, separate from the part 1 family.
  R13_CANDS <- c("krw_chg20", "fx_vol", "policy_gap", "fgn_share", "baa_spread", "fut10_cum")
  r13 <- do.call(rbind, lapply(names(TARGETS), function(tg) do.call(rbind, lapply(R13_CANDS, function(cv)
    do.call(rbind, lapply(1:2, function(k) { sp <- SPECS[k, ]
      D <- prep(tg, conds = c(REPS, cv))
      m <- lm(hyp_formula(conds = c(REPS, cv), trend = sp$trend, shock_type = FALSE), D); cf <- coefs(m)
      g <- function(term, col) { v <- cf[cf$term == term, col]; if (length(v)) v[1] else NA }
      data.frame(target = tg, cand = cv, spec = sp$spec, n = nobs(m), est = g(paste0("s:", cv), "est"), p = g(paste0("s:", cv), "p"),
                 vix_est = g("s:vix", "est"), vix_p = g("s:vix", "p"), cor_vix = cor(D$vix, D[[cv]])) }))))))
  r13$p_holm <- ave(r13$p, r13$spec, FUN = function(p) p.adjust(p, "holm"))
  res$r13 <- r13; save_tab(r13, "table6c_r13_exploratory")

  # R4: sup-Wald test for a break in beta0 (baseline), HAC, 15% trimming
  supw <- do.call(rbind, lapply(names(TARGETS), function(tg) {
    D <- prep(tg, conds = character(0)); Tn <- nrow(D); grid <- seq(floor(0.15 * Tn), ceiling(0.85 * Tn), by = 5)
    Wt <- sapply(grid, function(b) { D$post <- 1 * (seq_len(Tn) > b)
      m <- lm(dy ~ s + post + s:post + dy0 + hol + nous + fomc_d + mpc_d, D); V <- V_nw(m)
      coef(m)["s:post"]^2 / V["s:post", "s:post"] })
    j <- which.max(Wt); lam <- (0.85 * 0.85) / (0.15 * 0.15)   # lambda = ((1-from)*to)/(from*(1-to)) with from = .15, to = .85
    data.frame(target = tg, supW = Wt[j], break_date = D$date[grid[j]],
               p = strucchange:::pvalue.Fstats(Wt[j], type = "supF", k = 1, lambda = lam)) }))
  res$supwald <- supw; save_tab(supw, "R4_supwald")
  # R4 check (post-hoc, review 12-15): how fragile the break date is. Wald path on a 5%-95% grid; report the
  # maximum with 5% trimming, the maximum within 15% trimming, and the largest Wald value from 2015 on.
  supw_chk <- do.call(rbind, lapply(names(TARGETS), function(tg) {
    D <- prep(tg, conds = character(0)); Tn <- nrow(D); grid <- seq(floor(0.05 * Tn), ceiling(0.95 * Tn), by = 5)
    Wt <- sapply(grid, function(b) { D$post <- 1 * (seq_len(Tn) > b)
      m <- lm(dy ~ s + post + s:post + dy0 + hol + nous + fomc_d + mpc_d, D); V <- V_nw(m)
      coef(m)["s:post"]^2 / V["s:post", "s:post"] })
    in15 <- grid >= floor(0.15 * Tn) & grid <= ceiling(0.85 * Tn); late <- D$date[grid] >= as.Date("2015-01-01")
    pick <- function(ok, lab, lam) { j <- which(ok)[which.max(Wt[ok])]
      data.frame(target = tg, window = lab, supW = Wt[j], break_date = D$date[grid[j]],
                 p = if (is.na(lam)) NA else strucchange:::pvalue.Fstats(Wt[j], type = "supF", k = 1, lambda = lam)) }
    rbind(pick(rep(TRUE, length(grid)), "5% trimming", (0.95 * 0.95) / (0.05 * 0.05)),
          pick(in15, "15% trimming (R4)", (0.85 * 0.85) / (0.15 * 0.15)),
          pick(in15 & late, "largest Wald from 2015 on (15% grid, no p-value)", NA)) }))
  res$supwald_check <- supw_chk; save_tab(supw_chk, "R4b_supwald_trimming")
}

# ---- 4-8. GARCH-X (volatility spillover) ------------------------------------------
if (STAGE >= 3) {
  message("4-8 GARCH-X")
  garch <- do.call(rbind, lapply(names(TARGETS), function(tg) {
    D <- prep(tg, conds = character(0))
    mx <- as.matrix(D[, c("s", "dy0", DUMMIES)]); vx <- matrix(D$s^2 / 100, ncol = 1)   # s^2 in 100 bp^2
    mk_spec <- function(vxreg) {
      sp <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1), external.regressors = vxreg),
                       mean.model = list(armaOrder = c(0, 0), include.mean = TRUE, external.regressors = mx),
                       distribution.model = "std")
      # the default start sits on the lower bound of c and the optimizer stays there;
      # start inside the region (c >= 0 keeps the variance positive)
      if (!is.null(vxreg)) { setbounds(sp) <- list(vxreg1 = c(0, 100)); setstart(sp) <- list(vxreg1 = 0.1) }
      sp
    }
    fit  <- ugarchfit(mk_spec(vx), D$dy, solver = "hybrid")
    fit0 <- ugarchfit(mk_spec(NULL), D$dy, solver = "hybrid")
    lr <- 2 * (likelihood(fit) - likelihood(fit0))
    rc <- fit@fit$robust.matcoef
    nm <- c(mu = "intercept", setNames(c("s", "dy0", DUMMIES), paste0("mxreg", 1:6)), vxreg1 = "c (s^2/100)")
    data.frame(target = tg, term = rownames(rc), label = ifelse(rownames(rc) %in% names(nm), nm[rownames(rc)], rownames(rc)),
               est = rc[, 1], se = rc[, 2], t = rc[, 3], p = rc[, 4], loglik = likelihood(fit), loglik_no_c = likelihood(fit0),
               lr_c = lr, lr_p = 0.5 * pchisq(lr, 1, lower.tail = FALSE),   # c on the boundary: 50:50 chi-bar
               row.names = NULL) }))
  res$garchx <- garch; save_tab(garch, "table7_garchx")

  # N3 (design v6, 3-2-1): mean equation with s, mon, s x mon; variance with c_m s^2 mon + c_g s^2 (1 - mon).
  # Signed LR test of c_m = c_g against c_m > c_g; restricted model = common c (same mean equation).
  message("  N3: GARCH-X by shock type")
  n3 <- do.call(rbind, lapply(names(TARGETS), function(tg) {
    D <- prep(tg, conds = character(0))
    mx <- as.matrix(D[, c("s", "dy0", DUMMIES, "mon", "smon")])
    vx_u <- cbind(D$s^2 * D$mon, D$s^2 * (1 - D$mon)) / 100; vx_r <- matrix(D$s^2 / 100, ncol = 1)
    spec_n3 <- function(vxreg) {
      sp <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1), external.regressors = vxreg),
                       mean.model = list(armaOrder = c(0, 0), include.mean = TRUE, external.regressors = mx),
                       distribution.model = "std")
      k <- ncol(vxreg); setbounds(sp) <- setNames(rep(list(c(0, 100)), k), paste0("vxreg", 1:k))
      setstart(sp) <- setNames(as.list(rep(0.1, k)), paste0("vxreg", 1:k)); sp
    }
    fu <- ugarchfit(spec_n3(vx_u), D$dy, solver = "hybrid"); fr <- ugarchfit(spec_n3(vx_r), D$dy, solver = "hybrid")
    cu <- coef(fu); rc <- fu@fit$robust.matcoef; Vr <- fu@fit$robust.cvar; ix <- match(c("vxreg1", "vxreg2"), names(cu))
    lr <- max(0, 2 * (likelihood(fu) - likelihood(fr))); dc <- cu["vxreg1"] - cu["vxreg2"]
    se_d <- sqrt(Vr[ix[1], ix[1]] + Vr[ix[2], ix[2]] - 2 * Vr[ix[1], ix[2]])
    boundary <- any(cu[c("vxreg1", "vxreg2")] < 1e-6)
    data.frame(target = tg, c_m = cu["vxreg1"], se_c_m = rc["vxreg1", 2], c_g = cu["vxreg2"], se_c_g = rc["vxreg2", 2],
               c_common = coef(fr)["vxreg1"], beta_smon_mean = cu["mxreg8"], loglik_u = likelihood(fu), loglik_r = likelihood(fr),
               lr = lr, signed_root = sign(dc) * sqrt(lr), p_one = pnorm(-sign(dc) * sqrt(lr)),
               wald_t = dc / se_d, wald_p_one = pnorm(-dc / se_d), boundary = boundary, row.names = NULL) }))
  res$n3 <- n3; save_tab(n3, "table8b_n3_garchx")
}

# ---- 4-9. Part 4 (design v7, design note v7 in docs/): volatility spillover ----
# Pre-registered before running (commit 1a76750). Confirmatory: V1-V4 x 2 maturities, Holm 8.
# Descriptive (no correction): supplementary GARCH-X splits, VaR, direct multi-horizon regressions,
# 4-variable VAR, cointegration.
if (STAGE >= 3) {
  message("4-9 part 4: GARCH-X with log VIX, volatility forecasts, VaR, multi-horizon, VAR, cointegration")
  P4 <- list()
  lr_bound <- function(lr) 0.5 * pchisq(max(lr, 0), 1, lower.tail = FALSE)   # H0 on the boundary: 50:50 chi2(0), chi2(1)
  gx_spec <- function(mx, vx, model = "sGARCH") {
    sp <- ugarchspec(variance.model = list(model = model, garchOrder = c(1, 1), external.regressors = vx),
                     mean.model = list(armaOrder = c(0, 0), include.mean = TRUE, external.regressors = mx),
                     distribution.model = "std")
    if (!is.null(vx)) { k <- ncol(vx); nm <- paste0("vxreg", seq_len(k))
      setbounds(sp) <- setNames(rep(list(c(0, 100)), k), nm); setstart(sp) <- setNames(as.list(rep(0.1, k)), nm) }
    sp
  }
  gx_fit <- function(mx, vx, y, model = "sGARCH") {
    f <- ugarchfit(gx_spec(mx, vx, model), y, solver = "hybrid")
    if (f@fit$convergence != 0) stop("GARCH-X did not converge")
    f
  }
  vx_row <- function(f, lab) { cf <- coef(f); rc <- f@fit$robust.matcoef; v <- grep("^vxreg", names(cf), value = TRUE)
    data.frame(model = lab, term = c("alpha1", "beta1", v), est = cf[c("alpha1", "beta1", v)],
               se = rc[c("alpha1", "beta1", v), 2], loglik = likelihood(f), row.names = NULL) }
  lb_row <- function(f) { z <- as.numeric(residuals(f, standardize = TRUE))
    c(lb_z = Box.test(z, 10, "Ljung-Box")$p.value, lb_z2 = Box.test(z^2, 10, "Ljung-Box")$p.value) }
  raw <- function(D, v) { x <- A[[v]][match(D$date, A$date)]; stopifnot(!anyNA(x)); x }

  # ---- 4-1: V1 (d log VIX in the variance), V2 (s^2 coefficient by VIX regime) + supplementary ----
  gx <- list(); gtest <- list(); gsupp <- list(); gdiag <- list()
  for (tg in names(TARGETS)) {
    D <- prep(tg, conds = character(0)); lv <- raw(D, "vix")
    mx <- as.matrix(D[, c("s", "dy0", DUMMIES)]); s2 <- D$s^2 / 100
    f_c  <- gx_fit(mx, cbind(s2), D$dy)                        # c only (table 7)
    f_v1 <- gx_fit(mx, cbind(s2, lv), D$dy)                    # V1: + d log VIX
    lr1  <- 2 * (likelihood(f_v1) - likelihood(f_c))
    hv <- 1 * (lv > median(lv)); mx2 <- cbind(mx, hv = hv, shv = D$s * hv)
    f_u <- gx_fit(mx2, cbind(s2 * hv, s2 * (1 - hv), lv), D$dy)  # V2 unrestricted: c_hi, c_lo
    f_r <- gx_fit(mx2, cbind(s2, lv), D$dy)                      # V2 restricted: common c
    lr2 <- max(0, 2 * (likelihood(f_u) - likelihood(f_r))); cu <- coef(f_u)
    gx[[tg]] <- rbind(data.frame(target = tg, vx_row(f_c, "GARCH-X: c")), data.frame(target = tg, vx_row(f_v1, "V1: c + d logVIX")),
                      data.frame(target = tg, vx_row(f_u, "V2: c_hi, c_lo + d logVIX")))
    gtest[[tg]] <- rbind(
      data.frame(test = "V1 d(logVIX) > 0 (LR, chi-bar)", target = tg, effect = "d", effect_value = coef(f_v1)["vxreg2"],
                 stat = lr1, p = lr_bound(lr1), boundary = coef(f_v1)["vxreg2"] < 1e-6, row.names = NULL),
      data.frame(test = "V2 c_hi = c_lo (LR, two-sided)", target = tg, effect = "c_hi - c_lo", effect_value = cu["vxreg1"] - cu["vxreg2"],
                 stat = lr2, p = pchisq(lr2, 1, lower.tail = FALSE), boundary = any(cu[c("vxreg1", "vxreg2")] < 1e-6), row.names = NULL))
    gdiag[[tg]] <- data.frame(target = tg, model = c("GARCH-X: c", "V1"), rbind(lb_row(f_c), lb_row(f_v1)), row.names = NULL)

    # supplementary (no correction): asymmetry of the US shock, P1/P2 splits, gjrGARCH
    sp2 <- pmax(D$s, 0)^2 / 100; sm2 <- pmin(D$s, 0)^2 / 100
    f_a <- gx_fit(mx, cbind(sp2, sm2, lv), D$dy); ca <- coef(f_a)
    lra <- max(0, 2 * (likelihood(f_a) - likelihood(f_v1)))
    sup <- data.frame(check = "US up vs down shock: c+ = c-", target = tg, a = ca["vxreg1"], b = ca["vxreg2"],
                      lr = lra, p = pchisq(lra, 1, lower.tail = FALSE), row.names = NULL)
    split_test <- function(hz, lab, up_only = FALSE) {
      m2 <- cbind(mx, hz = hz, shz = D$s * hz)
      if (up_only) { vu <- cbind(sp2 * hz, sp2 * (1 - hz), sm2, lv); vr <- cbind(sp2, sm2, lv) }
      else         { vu <- cbind(s2 * hz, s2 * (1 - hz), lv);       vr <- cbind(s2, lv) }
      fu <- gx_fit(m2, vu, D$dy); fr <- gx_fit(m2, vr, D$dy); lr <- max(0, 2 * (likelihood(fu) - likelihood(fr)))
      data.frame(check = lab, target = tg, a = coef(fu)["vxreg1"], b = coef(fu)["vxreg2"], lr = lr,
                 p = pchisq(lr, 1, lower.tail = FALSE), row.names = NULL)
    }
    sup <- rbind(sup, split_test(1 * (raw(D, "abs_kr1y_gap") > median(raw(D, "abs_kr1y_gap"))), "P1 split: c(G high) = c(G low)"),
                 split_test(1 * (raw(D, "fut3_cum") > median(raw(D, "fut3_cum"))), "P2 split: c+(F high) = c+(F low)", up_only = TRUE))
    f_g0 <- gx_fit(mx, cbind(s2), D$dy, "gjrGARCH"); f_g1 <- gx_fit(mx, cbind(s2, lv), D$dy, "gjrGARCH")
    lrg <- 2 * (likelihood(f_g1) - likelihood(f_g0))
    sup <- rbind(sup, data.frame(check = "V1 under gjrGARCH: d > 0 (chi-bar)", target = tg, a = coef(f_g1)["vxreg2"],
                                 b = coef(f_g1)["gamma1"], lr = lrg, p = lr_bound(lrg), row.names = NULL))
    gsupp[[tg]] <- sup
  }
  P4$garchx <- do.call(rbind, gx); P4$supp <- do.call(rbind, gsupp); P4$diag <- do.call(rbind, gdiag)

  # ---- 4-2: rolling volatility forecasts G0 / G1 / G2, QLIKE + DMW (course dmwtestQLIKE) ----
  dmw_loss <- function(l1, l2) {          # same HAC variance as the course dmwtest / dmwtestQLIKE
    dt <- l1 - l2; nf <- length(dt); e <- dt - mean(dt); s0 <- sum(e^2) / nf; q <- round(nf^(1 / 3)); s2 <- 0
    for (L in seq_len(q)) s2 <- s2 + (1 - L / (q + 1)) * sum(e[(L + 1):nf] * e[1:(nf - L)]) / nf
    DMW <- sqrt(nf) * mean(dt) / sqrt(s0 + 2 * s2); c(DMW = DMW, p_one = pnorm(-DMW))   # H1: model 2 has smaller loss
  }
  qlike <- function(px, h) px / h - log(px / h) - 1
  cl <- if (requireNamespace("parallel", quietly = TRUE)) parallel::makeCluster(max(1, min(4, parallel::detectCores() - 1), na.rm = TRUE)) else NULL
  vf <- list(); vcmp <- list()
  for (tg in names(TARGETS)) {
    D <- prep(tg, conds = character(0)); lv <- raw(D, "vix")
    mx <- as.matrix(D[, c("s", "dy0", DUMMIES)]); s2 <- D$s^2 / 100
    nf <- if (nzchar(Sys.getenv("P4_TEST"))) 60 else nrow(D) - W   # P4_TEST: quick pipeline check
    roll <- function(vx) {
      r <- ugarchroll(gx_spec(mx, vx), D$dy, n.ahead = 1, forecast.length = nf, refit.every = STEP_H,
                      refit.window = "moving", window.size = W, solver = "hybrid", calculate.VaR = FALSE, cluster = cl)
      if (convergence(r) != 0) r <- resume(r, solver = "gosolnp", cluster = cl)
      stopifnot(convergence(r) == 0)
      as.data.frame(r, which = "density")[, c("Mu", "Sigma", "Shape", "Realized")]
    }
    g0 <- roll(NULL); g1 <- roll(cbind(s2)); g2 <- roll(cbind(s2, lv))
    i <- (nrow(D) - nf + 1):nrow(D); m1 <- res$oos[[tg]]$forecasts$M1[match(D$date[i], res$oos[[tg]]$forecasts$date)]
    stopifnot(!anyNA(m1), isTRUE(all.equal(g0$Realized, D$dy[i])))
    px <- pmax((D$dy[i] - m1)^2, 0.01)                         # volatility proxy: squared M1 forecast error (floor 0.01 bp^2)
    vf[[tg]] <- data.frame(date = D$date[i], dy = D$dy[i], m1 = m1, px = px,
                           mu0 = g0$Mu, h0 = g0$Sigma^2, nu0 = g0$Shape, mu1 = g1$Mu, h1 = g1$Sigma^2, nu1 = g1$Shape,
                           mu2 = g2$Mu, h2 = g2$Sigma^2, nu2 = g2$Shape)
    L <- lapply(c(G0 = "h0", G1 = "h1", G2 = "h2"), function(h) qlike(px, vf[[tg]][[h]]))
    M <- lapply(c(G0 = "h0", G1 = "h1", G2 = "h2"), function(h) (px - vf[[tg]][[h]])^2)
    one <- function(lab, a, b) { dq <- dmw_loss(L[[a]], L[[b]]); dm <- dmw_loss(M[[a]], M[[b]])
      data.frame(test = lab, target = tg, n = length(px), qlike_a = mean(L[[a]]), qlike_b = mean(L[[b]]),
                 mse_a = mean(M[[a]]), mse_b = mean(M[[b]]), stat = dq["DMW"], p = dq["p_one"],
                 dmw_mse = dm["DMW"], p_mse = dm["p_one"], row.names = NULL) }
    vcmp[[tg]] <- rbind(one("V3 G1 (s^2) vs G0 (QLIKE, DMW one-sided)", "G0", "G1"),
                        one("V4 G2 (s^2 + logVIX) vs G1 (QLIKE, DMW one-sided)", "G1", "G2"))
  }
  if (!is.null(cl)) parallel::stopCluster(cl)
  P4$vol_forecasts <- vf; P4$vol_compare <- do.call(rbind, vcmp)

  # Holm over the 8 confirmatory tests (V1-V4 x 2 maturities)
  conf <- rbind(do.call(rbind, gtest)[, c("test", "target", "effect_value", "stat", "p")],
                data.frame(test = P4$vol_compare$test, target = P4$vol_compare$target,
                           effect_value = 1 - P4$vol_compare$qlike_b / P4$vol_compare$qlike_a,   # relative QLIKE gain
                           stat = P4$vol_compare$stat, p = P4$vol_compare$p))
  conf$p_holm <- p.adjust(conf$p, "holm")
  conf$verdict <- ifelse(conf$p_holm < 0.05, "confirmed", ifelse(conf$p < 0.05, "unadjusted only", "not confirmed"))
  P4$tests <- conf

  # ---- 4-3: VaR for a rise in KTB yields (upper tail), descriptive ----
  kupiec <- function(v, p) { n <- length(v); x <- sum(v); pi <- x / n
    ll0 <- (n - x) * log(1 - p) + x * log(p); ll1 <- if (x == 0) n * log(1) else (n - x) * log(1 - pi) + x * log(pi)
    lr <- -2 * (ll0 - ll1); c(rate = pi, lr = lr, p = pchisq(lr, 1, lower.tail = FALSE)) }
  var_tab <- list()
  for (tg in names(TARGETS)) {
    f <- vf[[tg]]; D <- prep(tg, conds = character(0))
    e_all <- D$dy - res$oos[[tg]]$forecasts$M1[match(D$date, res$oos[[tg]]$forecasts$date)]
    i <- (nrow(D) - nrow(f) + 1):nrow(D); h_rm <- numeric(length(i)); h <- var(D$dy[1:W])   # RiskMetrics, lambda = 0.94
    for (k in seq_along(i)) { h_rm[k] <- h; h <- 0.94 * h + 0.06 * e_all[i[k]]^2 }
    for (q in c(0.01, 0.05)) {
      qs <- function(nu) qt(1 - q, df = nu) * sqrt((nu - 2) / nu)   # quantile of the unit-variance Student t
      vr <- list(RiskMetrics = f$m1 + sqrt(h_rm) * qnorm(1 - q),
                 G0 = f$mu0 + sqrt(f$h0) * qs(f$nu0), G1 = f$mu1 + sqrt(f$h1) * qs(f$nu1), G2 = f$mu2 + sqrt(f$h2) * qs(f$nu2))
      for (mname in names(vr)) { k <- kupiec(f$dy > vr[[mname]], q)
        var_tab[[length(var_tab) + 1]] <- data.frame(target = tg, level = q, model = mname, n = nrow(f), violations = sum(f$dy > vr[[mname]]),
                                                     rate = k["rate"], kupiec_lr = k["lr"], kupiec_p = k["p"],
                                                     mean_var_bp = mean(vr[[mname]]), row.names = NULL) }
    }
  }
  P4$var <- do.call(rbind, var_tab)

  # ---- 4-4: direct multi-horizon regressions (LN2 direct forecasts), descriptive ----
  lp <- list()
  for (tg in names(TARGETS)) {
    D <- prep(tg, conds = character(0)); n <- nrow(D)
    for (h in 1:10) {
      D$yh <- sapply(seq_len(n), function(r) if (r + h - 1 <= n) sum(D$dy[r:(r + h - 1)]) else NA)
      m  <- lm(reformulate(c("s", "dy0", DUMMIES), "yh"), D); cb <- coefs(m, NeweyWest(m, lag = max(L_NW, h), prewhite = FALSE))
      mm <- lm(reformulate(c("s", "mon", "smon", "dy0", DUMMIES), "yh"), D)
      Vm <- NeweyWest(mm, lag = max(L_NW, h), prewhite = FALSE); cm <- coefs(mm, Vm)
      g <- function(cf, tm, col) cf[[col]][cf$term == tm]
      lp[[length(lp) + 1]] <- data.frame(target = tg, h = h, beta = g(cb, "s", "est"), se = g(cb, "s", "se"),
        beta_growth = g(cm, "s", "est"), beta_monetary = g(cm, "s", "est") + g(cm, "smon", "est"),
        se_monetary = sqrt(Vm["s", "s"] + Vm["smon", "smon"] + 2 * Vm["s", "smon"]),
        diff = g(cm, "smon", "est"), t_diff = g(cm, "smon", "t"), n = nobs(m), row.names = NULL)
    }
  }
  P4$multi_horizon <- do.call(rbind, lp)

  # ---- 4-5: 4-variable VAR, Cholesky (US 2y, US 10y, KTB 3y, KTB 10y), descriptive ----
  Y <- data.frame(us2 = A$s_us2y, us10 = A$s_us10y, kr3 = A$dy_kr3y, kr10 = A$dy_kr10y)[A$date >= START, ]
  sel <- vars::VARselect(Y, lag.max = 10, type = "const"); p_var <- unname(sel$selection["SC(n)"])
  vm <- vars::VAR(Y, p = p_var, type = "const")
  fe <- vars::fevd(vm, n.ahead = 10)
  ir <- vars::irf(vm, impulse = c("us2", "us10"), response = c("kr3", "kr10"), n.ahead = 10, ortho = TRUE, boot = TRUE, runs = 200, seed = 2026)
  irf_tab <- do.call(rbind, lapply(c("us2", "us10"), function(im) do.call(rbind, lapply(c("kr3", "kr10"), function(rs)
    data.frame(impulse = im, response = rs, h = 0:10, irf = ir$irf[[im]][, rs], lo = ir$Lower[[im]][, rs], hi = ir$Upper[[im]][, rs])))))
  fevd_tab <- do.call(rbind, lapply(c("kr3", "kr10"), function(rs) data.frame(response = rs, h = 1:10, fe[[rs]], row.names = NULL)))
  gc_kr <- vars::causality(vm, cause = c("kr3", "kr10"))$Granger; gc_us <- vars::causality(vm, cause = c("us2", "us10"))$Granger
  granger_var <- data.frame(cause = c("KTB -> US", "US -> KTB"), F = c(gc_kr$statistic, gc_us$statistic),
                            p = c(gc_kr$p.value, gc_us$p.value), row.names = NULL)
  starts <- seq(1, nrow(Y) - W + 1, by = STEP_H)
  roll_fevd <- do.call(rbind, lapply(starts, function(s0) {
    yw <- Y[s0:(s0 + W - 1), ]; v <- vars::VAR(yw, p = p_var, type = "const"); fw <- vars::fevd(v, n.ahead = 10)
    data.frame(end_date = A$date[A$date >= START][s0 + W - 1],
               us_share_kr3 = sum(fw$kr3[10, c("us2", "us10")]), us_share_kr10 = sum(fw$kr10[10, c("us2", "us10")])) }))
  P4$var_model <- list(lag_bic = p_var, selection = sel$selection, irf = irf_tab, fevd = fevd_tab, granger = granger_var, rolling_fevd = roll_fevd)

  # ---- 4-6: cointegration of yield levels (Korean close t, last US close before t), descriptive ----
  ui <- findInterval(A$date - 1, us$date); ki <- match(A$date, kr$date)
  co <- do.call(rbind, lapply(list(c("kr10y", "us10y"), c("kr3y", "us2y")), function(pr) {
    L <- cbind(kr[[pr[1]]][ki], us[[pr[2]]][ui])[A$date >= START, ]; L <- L[complete.cases(L), ]; colnames(L) <- c("kr", "us")
    po <- ca.po(L, demean = "constant", type = "Pz"); jo <- ca.jo(L, type = "trace", ecdet = "const", K = 2)
    js <- setNames(jo@teststat, rownames(jo@cval))                  # teststat is unnamed, same order as cval
    data.frame(pair = paste(pr, collapse = " ~ "), n = nrow(L), po_stat = po@teststat, po_cv5 = po@cval[1, "5pct"],
               po_reject = po@teststat > po@cval[1, "5pct"], jo_r0 = js["r = 0  |"], jo_r0_cv5 = jo@cval["r = 0  |", "5pct"],
               jo_r1 = js["r <= 1 |"], jo_r1_cv5 = jo@cval["r <= 1 |", "5pct"],
               jo_reject_r0 = js["r = 0  |"] > jo@cval["r = 0  |", "5pct"], row.names = NULL) }))
  P4$coint <- co

  res$part4 <- P4
  save(res, file = file.path(OUT, "Team15_result.RData"))   # interim save (overwritten at the end)
  save_tab(P4$tests, "table9_part4_confirmatory"); save_tab(P4$garchx, "table9b_part4_garchx")
  save_tab(P4$supp, "table9c_part4_supplementary"); save_tab(P4$diag, "table9d_part4_diagnostics")
  save_tab(P4$vol_compare, "table9e_part4_vol_forecast"); save_tab(P4$var, "table9f_part4_var")
  save_tab(P4$multi_horizon, "table9g_part4_multi_horizon"); save_tab(fevd_tab, "table9h_part4_fevd")
  save_tab(granger_var, "table9i_part4_var_granger"); save_tab(co, "table9j_part4_cointegration")
}

# ---- 4-10. Part 5 (design v8, design note v8 in docs/): decomposing the rising US share ----
# Variance ratio VR = b^2 var(s) / (b^2 var(s) + var(e)) from the baseline regression, early
# (2010-2019) vs late (2020-2026) sample. logit VR difference = 2 dlog|b| + dlog var(s) - dlog var(e),
# exactly. Moving block bootstrap within each period; L2-L5 x 2 maturities, Holm over 8.
if (STAGE >= 3) {
  message("4-10 part 5: US share decomposition, block bootstrap, VAR by period, conditional VR")
  P5 <- list()
  SPLIT <- as.Date("2020-01-01")
  B5 <- as.integer(Sys.getenv("P5_B", "1999"))
  XCOLS <- c("s", "dy0", DUMMIES)
  vr_stats <- function(X, y) {
    f <- lm.fit(X, y); b <- f$coefficients[["s"]]
    vs <- var(X[, "s"]); ve <- var(f$residuals)
    c(beta = b, var_s = vs, var_e = ve, vr = b^2 * vs / (b^2 * vs + ve))
  }
  dec <- function(e, l) {          # e, l: vr_stats of the early and late period
    lg <- function(v) log(v / (1 - v))
    c(vr_early = e[["vr"]], vr_late = l[["vr"]], d_vr = l[["vr"]] - e[["vr"]],
      d_logit = lg(l[["vr"]]) - lg(e[["vr"]]),
      C_s = log(l[["var_s"]] / e[["var_s"]]), C_beta = 2 * log(abs(l[["beta"]]) / abs(e[["beta"]])),
      C_e = -log(l[["var_e"]] / e[["var_e"]]))
  }
  mbb <- function(n, L) { k <- ceiling(n / L); st <- sample.int(n - L + 1, k, replace = TRUE)
    as.vector(outer(0:(L - 1), st, "+"))[seq_len(n)] }
  boot_dec <- function(XE, yE, XL, yL, L, B) {
    t(replicate(B, { ie <- mbb(nrow(XE), L); il <- mbb(nrow(XL), L)
      dec(vr_stats(XE[ie, , drop = FALSE], yE[ie]), vr_stats(XL[il, , drop = FALSE], yL[il])) }))
  }
  p_one <- function(th, bt) (1 + sum(bt - th >= th)) / (length(bt) + 1)           # H1: theta > 0
  p_two <- function(th, bt) (1 + sum(abs(bt - th) >= abs(th))) / (length(bt) + 1)
  mk <- function(D) { X <- cbind("(Intercept)" = 1, as.matrix(D[, XCOLS])); list(X = X, y = D$dy) }

  dec_tab <- list(); stats_tab <- list(); tests <- list(); rob <- list(); boots <- list(); early2 <- list(); ph_ci <- list()
  for (tg in names(TARGETS)) {
    D <- prep(tg, conds = character(0))
    E <- mk(D[D$date < SPLIT, ]); Lt <- mk(D[D$date >= SPLIT, ])
    se <- vr_stats(E$X, E$y); sl <- vr_stats(Lt$X, Lt$y); d0 <- dec(se, sl)
    stats_tab[[tg]] <- data.frame(target = tg, period = c("2010-2019", "2020-2026"), n = c(nrow(E$X), nrow(Lt$X)),
                                  rbind(se, sl), row.names = NULL)
    set.seed(2026); bt <- boot_dec(E$X, E$y, Lt$X, Lt$y, 20, B5); boots[[tg]] <- bt
    ci <- function(v) quantile(v, c(0.025, 0.975), names = FALSE)
    th5 <- d0[["C_s"]] - d0[["C_beta"]]; bt5 <- bt[, "C_s"] - bt[, "C_beta"]
    tests[[tg]] <- data.frame(
      test = c("L1 VR late > early (confirmation)", "L2 C_s > 0 (bigger US shocks)", "L3 C_beta != 0 (pass-through)",
               "L4 C_e != 0 (Korea-specific variance)", "L5 C_s > C_beta (shock size dominates)"),
      target = tg,
      estimate = c(d0[["d_vr"]], d0[["C_s"]], d0[["C_beta"]], d0[["C_e"]], th5),
      lo = c(ci(bt[, "d_vr"])[1], ci(bt[, "C_s"])[1], ci(bt[, "C_beta"])[1], ci(bt[, "C_e"])[1], ci(bt5)[1]),
      hi = c(ci(bt[, "d_vr"])[2], ci(bt[, "C_s"])[2], ci(bt[, "C_beta"])[2], ci(bt[, "C_e"])[2], ci(bt5)[2]),
      p = c(p_one(d0[["d_vr"]], bt[, "d_vr"]), p_one(d0[["C_s"]], bt[, "C_s"]), p_two(d0[["C_beta"]], bt[, "C_beta"]),
            p_two(d0[["C_e"]], bt[, "C_e"]), p_one(th5, bt5)), row.names = NULL)
    dec_tab[[tg]] <- data.frame(target = tg, t(d0), row.names = NULL)
    # robustness (reported only): block length 10 and 60; late period without 2020
    for (Lb in c(10, 60)) { set.seed(2026); bb <- boot_dec(E$X, E$y, Lt$X, Lt$y, Lb, B5)
      rob[[paste(tg, Lb)]] <- data.frame(target = tg, check = paste0("block ", Lb), t(d0),
        p_L1 = p_one(d0[["d_vr"]], bb[, "d_vr"]), p_L2 = p_one(d0[["C_s"]], bb[, "C_s"]), p_L3 = p_two(d0[["C_beta"]], bb[, "C_beta"]),
        p_L4 = p_two(d0[["C_e"]], bb[, "C_e"]), p_L5 = p_one(th5, bb[, "C_s"] - bb[, "C_beta"]), row.names = NULL) }
    L2 <- mk(D[D$date >= SPLIT & format(D$date, "%Y") != "2020", ])
    d2 <- dec(se, vr_stats(L2$X, L2$y)); set.seed(2026); bb <- boot_dec(E$X, E$y, L2$X, L2$y, 20, B5)
    rob[[paste(tg, "no2020")]] <- data.frame(target = tg, check = "late period without 2020", t(d2),
      p_L1 = p_one(d2[["d_vr"]], bb[, "d_vr"]), p_L2 = p_one(d2[["C_s"]], bb[, "C_s"]), p_L3 = p_two(d2[["C_beta"]], bb[, "C_beta"]),
      p_L4 = p_two(d2[["C_e"]], bb[, "C_e"]), p_L5 = p_one(d2[["C_s"]] - d2[["C_beta"]], bb[, "C_s"] - bb[, "C_beta"]), row.names = NULL)
    # early period without 2010 (post-hoc check recorded 11-30 before running, reported only)
    E2 <- mk(D[D$date < SPLIT & format(D$date, "%Y") != "2010", ])
    se2 <- vr_stats(E2$X, E2$y); early2[[tg]] <- se2
    d4 <- dec(se2, sl); set.seed(2026); bb <- boot_dec(E2$X, E2$y, Lt$X, Lt$y, 20, B5)
    rob[[paste(tg, "no2010")]] <- data.frame(target = tg, check = "early period without 2010", t(d4),
      p_L1 = p_one(d4[["d_vr"]], bb[, "d_vr"]), p_L2 = p_one(d4[["C_s"]], bb[, "C_s"]), p_L3 = p_two(d4[["C_beta"]], bb[, "C_beta"]),
      p_L4 = p_two(d4[["C_e"]], bb[, "C_e"]), p_L5 = p_one(d4[["C_s"]] - d4[["C_beta"]], bb[, "C_s"] - bb[, "C_beta"]), row.names = NULL)
    # post-hoc sample checks added after review (12-14), reported only: late period without the
    # 2022-2024 tightening; the same with 2010 also dropped; early period starting after the
    # 10-year beta break found by sup-Wald (R4, 2012-08), or at the start of 2012
    yr <- format(D$date, "%Y"); no2224 <- !yr %in% c("2022", "2023", "2024")
    brk10 <- as.Date(res$supwald$break_date[res$supwald$target == "k10"])
    ph <- list("late period without 2022-2024" = list(e = D$date < SPLIT, l = D$date >= SPLIT & no2224),
               "early without 2010, late without 2022-2024" = list(e = D$date < SPLIT & yr != "2010", l = D$date >= SPLIT & no2224),
               "early period from 2012-01-01" = list(e = D$date < SPLIT & D$date >= as.Date("2012-01-01"), l = D$date >= SPLIT),
               "early period after the 10y beta break" = list(e = D$date < SPLIT & D$date > brk10, l = D$date >= SPLIT))
    for (lab in names(ph)) {
      Ex <- mk(D[ph[[lab]]$e, ]); Lx <- mk(D[ph[[lab]]$l, ])
      dx <- dec(vr_stats(Ex$X, Ex$y), vr_stats(Lx$X, Lx$y)); set.seed(2026); bb <- boot_dec(Ex$X, Ex$y, Lx$X, Lx$y, 20, B5)
      tm <- c("d_vr", "C_s", "C_beta", "C_e")
      ph_ci[[paste(tg, lab)]] <- data.frame(target = tg, check = lab, term = tm, estimate = unname(dx[tm]),
        lo = sapply(tm, function(v) ci(bb[, v])[1]), hi = sapply(tm, function(v) ci(bb[, v])[2]), row.names = NULL)
      rob[[paste(tg, lab)]] <- data.frame(target = tg, check = lab, t(dx),
        p_L1 = p_one(dx[["d_vr"]], bb[, "d_vr"]), p_L2 = p_one(dx[["C_s"]], bb[, "C_s"]), p_L3 = p_two(dx[["C_beta"]], bb[, "C_beta"]),
        p_L4 = p_two(dx[["C_e"]], bb[, "C_e"]), p_L5 = p_one(dx[["C_s"]] - dx[["C_beta"]], bb[, "C_s"] - bb[, "C_beta"]), row.names = NULL)
    }
    # same-maturity shock for the 3y target (added 11-30 after the main results, rule written before running, reported only)
    if (tg == "k3") {
      D3 <- prep(tg, conds = character(0), shock = "us3y")
      E3 <- mk(D3[D3$date < SPLIT, ]); L3 <- mk(D3[D3$date >= SPLIT, ])
      d3 <- dec(vr_stats(E3$X, E3$y), vr_stats(L3$X, L3$y)); set.seed(2026); bb <- boot_dec(E3$X, E3$y, L3$X, L3$y, 20, B5)
      rob[[paste(tg, "us3y")]] <- data.frame(target = tg, check = "shock us3y", t(d3),
        p_L1 = p_one(d3[["d_vr"]], bb[, "d_vr"]), p_L2 = p_one(d3[["C_s"]], bb[, "C_s"]), p_L3 = p_two(d3[["C_beta"]], bb[, "C_beta"]),
        p_L4 = p_two(d3[["C_e"]], bb[, "C_e"]), p_L5 = p_one(d3[["C_s"]] - d3[["C_beta"]], bb[, "C_s"] - bb[, "C_beta"]), row.names = NULL)
    }
  }
  tst <- do.call(rbind, tests)
  fam <- !startsWith(tst$test, "L1")
  tst$p_holm <- NA; tst$p_holm[fam] <- p.adjust(tst$p[fam], "holm")
  tst$verdict <- ifelse(!fam, ifelse(tst$p < 0.05, "confirmed (direction seen before)", "not confirmed"),
                        ifelse(tst$p_holm < 0.05, "confirmed", ifelse(tst$p < 0.05, "significant before correction", "not confirmed")))
  P5$period_stats <- do.call(rbind, stats_tab); P5$decomposition <- do.call(rbind, dec_tab)
  P5$tests <- tst; P5$robustness <- do.call(rbind, rob); P5$posthoc_ci <- do.call(rbind, ph_ci)
  # partial counterfactuals for section 5.2 of the paper: put one term back at its 2010-2019 value,
  # keep the other two at 2020-2026 values, and recompute eq. (2)
  cfv <- function(b, vs, ve) b^2 * vs / (b^2 * vs + ve)
  cf_row <- function(tg, e, l, lab)
    data.frame(target = tg, early_period = lab, vr_early = e[["vr"]], vr_late = l[["vr"]],
               vr_late_with_early_shock_var = cfv(l[["beta"]], e[["var_s"]], l[["var_e"]]),
               vr_late_with_early_beta = cfv(e[["beta"]], l[["var_s"]], l[["var_e"]]),
               beta_early_over_late = e[["beta"]] / l[["beta"]], row.names = NULL)
  P5$counterfactual <- do.call(rbind, lapply(names(TARGETS), function(tg) {
    l <- unlist(stats_tab[[tg]][2, c("beta", "var_s", "var_e", "vr")])
    rbind(cf_row(tg, unlist(stats_tab[[tg]][1, c("beta", "var_s", "var_e", "vr")]), l, "2010-2019"),
          cf_row(tg, early2[[tg]], l, "2011-2019 (post-hoc)")) }))

  # ---- VAR (part 4 specification) by period: 10-day FEVD US share, block bootstrap (reported only) ----
  Y <- data.frame(us2 = A$s_us2y, us10 = A$s_us10y, kr3 = A$dy_kr3y, kr10 = A$dy_kr10y)
  pv <- res$part4$var_model$lag_bic
  fev_share <- function(Yp) { f <- vars::fevd(vars::VAR(Yp, p = pv, type = "const"), n.ahead = 10)
    c(kr3 = sum(f$kr3[10, c("us2", "us10")]), kr10 = sum(f$kr10[10, c("us2", "us10")])) }
  YE <- Y[A$date < SPLIT, ]; YL <- Y[A$date >= SPLIT, ]
  fE <- fev_share(YE); fL <- fev_share(YL)
  set.seed(2026)
  fb <- t(replicate(B5, fev_share(YL[mbb(nrow(YL), 20), ]) - fev_share(YE[mbb(nrow(YE), 20), ])))
  P5$var_fevd <- data.frame(response = c("kr3", "kr10"), share_early = fE, share_late = fL, diff = fL - fE,
                            lo = apply(fb, 2, quantile, 0.025), hi = apply(fb, 2, quantile, 0.975),
                            p_one = sapply(1:2, function(j) p_one((fL - fE)[j], fb[, j])), row.names = NULL)

  # ---- conditional variance ratio with GARCH (LN4), descriptive ----
  g11 <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1)),
                    mean.model = list(armaOrder = c(0, 0), include.mean = TRUE), distribution.model = "std")
  cvr <- list(); cyear <- list()
  for (tg in names(TARGETS)) {
    D <- prep(tg, conds = character(0)); D$yr <- factor(format(D$date, "%Y"))
    fs <- ugarchfit(g11, D$s, solver = "hybrid"); hs <- as.numeric(sigma(fs))^2
    m <- lm(dy ~ s:yr + yr + dy0 + hol + nous + fomc_d + mpc_d, D)
    by <- coef(m)[paste0("s:yr", levels(D$yr))]; b_t <- by[as.integer(D$yr)]
    fe <- ugarchfit(g11, residuals(m), solver = "hybrid"); he <- as.numeric(sigma(fe))^2
    if (fs@fit$convergence != 0 || fe@fit$convergence != 0) stop("GARCH for the conditional VR did not converge")
    vr_t <- b_t^2 * hs / (b_t^2 * hs + he)
    cvr[[tg]] <- data.frame(target = tg, date = D$date, vr = vr_t, h_s = hs, h_e = he, beta_year = b_t, row.names = NULL)
    yy <- levels(D$yr); mhs <- tapply(hs, D$yr, mean); mhe <- tapply(he, D$yr, mean)
    vry <- by^2 * mhs / (by^2 * mhs + mhe)
    cyear[[tg]] <- data.frame(target = tg, year = as.integer(yy), beta = by, mean_h_s = mhs, mean_h_e = mhe, vr = vry,
                              c_s = log(mhs / mean(mhs)), c_beta = 2 * log(abs(by) / exp(mean(log(abs(by))))),
                              c_e = -log(mhe / mean(mhe)), row.names = NULL)
  }
  P5$cond_vr <- do.call(rbind, cvr); P5$cond_vr_year <- do.call(rbind, cyear)
  # paper section 6: the yearly terms averaged over 2020-2026 minus 2010-2019 (post-hoc, descriptive),
  # with all years, without 2010, and without 2010 and 2022-2024
  yr_dec <- function(tg, drop) { x <- P5$cond_vr_year[P5$cond_vr_year$target == tg & !P5$cond_vr_year$year %in% drop, ]
    m <- function(v) mean(v[x$year >= 2020]) - mean(v[x$year < 2020])
    data.frame(target = tg, years_dropped = if (length(drop)) paste(drop, collapse = " ") else "none",
               C_s = m(log(x$mean_h_s)), C_beta = m(2 * log(abs(x$beta))), C_e = -m(log(x$mean_h_e)), row.names = NULL) }
  P5$year_decomp <- do.call(rbind, lapply(names(TARGETS), function(tg)
    rbind(yr_dec(tg, NULL), yr_dec(tg, 2010), yr_dec(tg, c(2010, 2022:2024)))))

  # ---- break in the size of US shocks (LN1), descriptive: sup-Wald on the mean of s^2, HAC ----
  # (s = 0 on some days, so the test is on s^2 itself rather than log s^2)
  P5$supwald_s2 <- do.call(rbind, lapply(names(TARGETS), function(tg) {
    D <- prep(tg, conds = character(0)); D$s2 <- D$s^2; Tn <- nrow(D)
    grid <- seq(floor(0.15 * Tn), ceiling(0.85 * Tn), by = 5)
    Wt <- sapply(grid, function(b) { D$post <- 1 * (seq_len(Tn) > b); m <- lm(s2 ~ post, D); V <- V_nw(m)
      coef(m)["post"]^2 / V["post", "post"] })
    j <- which.max(Wt); lam <- (0.85 * 0.85) / (0.15 * 0.15)
    data.frame(target = tg, shock = TARGETS[[tg]]["s"], supW = Wt[j], break_date = D$date[grid[j]],
               p = strucchange:::pvalue.Fstats(Wt[j], type = "supF", k = 1, lambda = lam), row.names = NULL) }))

  res$part5 <- P5
  save_tab(P5$tests, "table10_part5_confirmatory"); save_tab(P5$period_stats, "table10b_part5_period_stats")
  save_tab(P5$robustness, "table10c_part5_robustness"); save_tab(P5$posthoc_ci, "table10i_part5_posthoc_ci"); save_tab(P5$counterfactual, "table10g_part5_counterfactual"); save_tab(P5$var_fevd, "table10d_part5_var_fevd")
  save_tab(P5$cond_vr_year, "table10e_part5_conditional_vr_year"); save_tab(P5$supwald_s2, "table10f_part5_supwald_s2")
  save_tab(P5$year_decomp, "table10h_part5_year_decomposition")
  save(res, file = file.path(OUT, "Team15_result.RData"))   # interim save (overwritten at the end)
}

# ---- 4-11. Part 6 (design v9, design note v9 in docs/): persistence and variance channel ----
# M: 4-variable VAR (part 5 specification) by period, paired US yield first in the Cholesky order,
# cumulative response of the KTB yield to a 1 bp US move over 1..10 days; M1 dCIRF(10) > 0,
# M2 dD != 0 with D = CIRF(10) - CIRF(1); moving block bootstrap as in part 5, Holm over 4.
# Check: direct multi-horizon regressions by period (HAC). G: GARCH-X by period and the share of
# the Korean residual variance created by US shocks, VS = c m / (omega + c m) (descriptive).
if (STAGE >= 3) {
  message("4-11 part 6: persistence by period (VAR CIRF, direct regressions), variance channel (GARCH-X by period)")
  P6 <- list()
  Y6  <- data.frame(us2 = A$s_us2y, us10 = A$s_us10y, kr3 = A$dy_kr3y, kr10 = A$dy_kr10y)
  ORD <- list(k3 = c("us2", "us10", "kr3", "kr10"), k10 = c("us10", "us2", "kr3", "kr10"))
  RSP <- c(k3 = "kr3", k10 = "kr10")
  pv6 <- res$part4$var_model$lag_bic
  # cumulative response over h = 1..H days to a shock that moves the first variable by 1 bp on impact
  var_cirf <- function(Z, resp, p = pv6, H = 10) {
    Z <- as.matrix(Z); n <- nrow(Z); K <- ncol(Z)
    X <- cbind(1, do.call(cbind, lapply(1:p, function(l) Z[(p - l + 1):(n - l), , drop = FALSE])))
    Yt <- Z[(p + 1):n, , drop = FALSE]
    Bc <- qr.solve(X, Yt); U <- Yt - X %*% Bc
    P <- t(chol(crossprod(U) / (nrow(U) - ncol(X))))
    Al <- lapply(1:p, function(l) t(Bc[1 + (l - 1) * K + 1:K, , drop = FALSE]))
    Phi <- list(diag(K))
    for (h in seq_len(H - 1)) { M <- matrix(0, K, K)
      for (l in 1:min(h, p)) M <- M + Al[[l]] %*% Phi[[h - l + 1]]
      Phi[[h + 1]] <- M }
    j <- match(resp, colnames(Z))
    cumsum(sapply(Phi, function(F) (F %*% P[, 1])[j])) / P[1, 1]
  }
  isE <- A$date < SPLIT
  m_stats <- function(cE, cL) c(dC10 = cL[10] - cE[10], dD = (cL[10] - cL[1]) - (cE[10] - cE[1]))
  boot_cirf <- function(ZE, ZL, resp, L, B, p = pv6) {
    lapply(seq_len(B), function(b) list(E = var_cirf(ZE[mbb(nrow(ZE), L), ], resp, p),
                                        L = var_cirf(ZL[mbb(nrow(ZL), L), ], resp, p)))
  }
  m_tests <- list(); m_curves <- list(); m_rob <- list()
  for (tg in names(TARGETS)) {
    ZE <- Y6[isE, ORD[[tg]]]; ZL <- Y6[!isE, ORD[[tg]]]
    cE <- var_cirf(ZE, RSP[[tg]]); cL <- var_cirf(ZL, RSP[[tg]]); th <- m_stats(cE, cL)
    set.seed(2026); bt <- boot_cirf(ZE, ZL, RSP[[tg]], 20, B5)
    bs <- t(sapply(bt, function(x) m_stats(x$E, x$L)))
    ci <- function(v) quantile(v, c(0.025, 0.975), names = FALSE)
    m_tests[[tg]] <- data.frame(
      test = c("M1 dCIRF(10) > 0 (stronger pass-through persists)", "M2 dD != 0 (change after day 1)"),
      target = tg, early = c(cE[10], cE[10] - cE[1]), late = c(cL[10], cL[10] - cL[1]), estimate = th,
      lo = c(ci(bs[, "dC10"])[1], ci(bs[, "dD"])[1]), hi = c(ci(bs[, "dC10"])[2], ci(bs[, "dD"])[2]),
      p = c(p_one(th[["dC10"]], bs[, "dC10"]), p_two(th[["dD"]], bs[, "dD"])), row.names = NULL)
    bE <- sapply(bt, `[[`, "E"); bL <- sapply(bt, `[[`, "L")     # 10 x B
    q <- function(M, pr) apply(M, 1, quantile, pr, names = FALSE)
    m_curves[[tg]] <- data.frame(target = tg, period = rep(c("2010-2019", "2020-2026"), each = 10), h = rep(1:10, 2),
                                 cirf = c(cE, cL), lo90 = c(q(bE, 0.05), q(bL, 0.05)), hi90 = c(q(bE, 0.95), q(bL, 0.95)),
                                 row.names = NULL)
    # robustness (reported only): block length 10 and 60, VAR lag 2
    for (cfg in list(list(L = 10, p = pv6, nm = "block 10"), list(L = 60, p = pv6, nm = "block 60"),
                     list(L = 20, p = 2, nm = "VAR lag 2"))) {
      cE2 <- var_cirf(ZE, RSP[[tg]], cfg$p); cL2 <- var_cirf(ZL, RSP[[tg]], cfg$p); th2 <- m_stats(cE2, cL2)
      set.seed(2026); b2 <- t(sapply(boot_cirf(ZE, ZL, RSP[[tg]], cfg$L, B5, cfg$p), function(x) m_stats(x$E, x$L)))
      m_rob[[paste(tg, cfg$nm)]] <- data.frame(target = tg, check = cfg$nm, cirf10_early = cE2[10], cirf10_late = cL2[10],
        dC10 = th2[["dC10"]], p_M1 = p_one(th2[["dC10"]], b2[, "dC10"]), dD = th2[["dD"]], p_M2 = p_two(th2[["dD"]], b2[, "dD"]),
        row.names = NULL) }
  }
  mt <- do.call(rbind, m_tests); mt$p_holm <- p.adjust(mt$p, "holm")
  mt$verdict <- ifelse(mt$p_holm < 0.05, "confirmed", ifelse(mt$p < 0.05, "significant before correction", "not confirmed"))
  P6$tests <- mt; P6$cirf <- do.call(rbind, m_curves); P6$robustness <- do.call(rbind, m_rob)

  # VAR stability (appendix diagnostics): largest modulus of the companion-matrix eigenvalues, < 1 = stable
  var_maxroot <- function(Z, p) {
    Z <- as.matrix(Z); n <- nrow(Z); K <- ncol(Z)
    X <- cbind(1, do.call(cbind, lapply(1:p, function(l) Z[(p - l + 1):(n - l), , drop = FALSE])))
    Bc <- qr.solve(X, Z[(p + 1):n, , drop = FALSE])
    Cm <- rbind(do.call(cbind, lapply(1:p, function(l) t(Bc[1 + (l - 1) * K + 1:K, , drop = FALSE]))),
                if (p > 1) cbind(diag(K * (p - 1)), matrix(0, K * (p - 1), K)))
    max(Mod(eigen(Cm, only.values = TRUE)$values))
  }
  P6$var_roots <- do.call(rbind, lapply(unique(c(pv6, 2)), function(p) data.frame(lag = p,
    full = var_maxroot(Y6, p), early = var_maxroot(Y6[isE, ], p), late = var_maxroot(Y6[!isE, ], p))))

  # ---- check: direct multi-horizon regressions by period (horizons stay inside the period) ----
  lp6 <- list()
  for (tg in names(TARGETS)) {
    D <- prep(tg, conds = character(0))
    for (h in 1:10) {
      est <- lapply(list(E = D[D$date < SPLIT, ], L = D[D$date >= SPLIT, ]), function(Dk) { n <- nrow(Dk)
        Dk$yh <- sapply(seq_len(n), function(r) if (r + h - 1 <= n) sum(Dk$dy[r:(r + h - 1)]) else NA)
        m <- lm(reformulate(c("s", "dy0", DUMMIES), "yh"), Dk)
        cf <- coefs(m, NeweyWest(m, lag = max(L_NW, h), prewhite = FALSE)); cf[cf$term == "s", c("est", "se")] })
      z <- (est$L$est - est$E$est) / sqrt(est$L$se^2 + est$E$se^2)
      lp6[[length(lp6) + 1]] <- data.frame(target = tg, h = h, b_early = est$E$est, se_early = est$E$se,
        b_late = est$L$est, se_late = est$L$se, diff = est$L$est - est$E$est, z = z, p_one = pnorm(-z), row.names = NULL)
    }
  }
  P6$direct <- do.call(rbind, lp6)

  # ---- G: GARCH-X by period, variance-channel share VS (descriptive) ----
  gx_fit <- function(y, mx, vx) {
    sp <- ugarchspec(variance.model = list(model = "sGARCH", garchOrder = c(1, 1), external.regressors = vx),
                     mean.model = list(armaOrder = c(0, 0), include.mean = TRUE, external.regressors = mx),
                     distribution.model = "std")
    if (!is.null(vx)) { setbounds(sp) <- list(vxreg1 = c(0, 100)); setstart(sp) <- list(vxreg1 = 0.1) }
    for (sv in c("hybrid", "solnp", "gosolnp")) {
      set.seed(2026)
      f <- tryCatch(ugarchfit(sp, y, solver = sv), error = function(e) NULL)
      if (!is.null(f) && f@fit$convergence == 0) return(list(fit = f, solver = sv))
    }
    stop("GARCH-X by period did not converge with any solver")
  }
  ps <- res$part5$period_stats
  gtab <- list()
  for (tg in names(TARGETS)) {
    D <- prep(tg, conds = character(0))
    for (k in c("2010-2019", "2020-2026")) {
      Dk <- if (k == "2010-2019") D[D$date < SPLIT, ] else D[D$date >= SPLIT, ]
      cols <- c("s", "dy0", DUMMIES); cols <- cols[sapply(cols, function(v) var(Dk[[v]]) > 0)]   # drop all-zero dummies
      mx <- as.matrix(Dk[, cols]); vx <- matrix(Dk$s^2 / 100, ncol = 1)
      g1 <- gx_fit(Dk$dy, mx, vx); g0 <- gx_fit(Dk$dy, mx, NULL)
      cf <- coef(g1$fit); rc <- g1$fit@fit$robust.matcoef
      lr <- 2 * (likelihood(g1$fit) - likelihood(g0$fit))
      om <- cf[["omega"]]; al <- cf[["alpha1"]]; bh <- cf[["beta1"]]; cc <- cf[["vxreg1"]]; m <- mean(vx)
      pers <- al + bh; ok <- pers < 0.999
      vs <- if (ok) cc * m / (om + cc * m) else NA
      st <- ps[ps$target == tg & ps$period == k, ]
      us_var <- st$beta^2 * st$var_s
      z <- as.numeric(residuals(g1$fit, standardize = TRUE))
      gtab[[paste(tg, k)]] <- data.frame(target = tg, period = k, n = nrow(Dk), omega = om, alpha = al, beta_h = bh,
        persistence = pers, c = cc, se_c = rc["vxreg1", 2], lr_c = lr, lr_p = 0.5 * pchisq(max(lr, 0), 1, lower.tail = FALSE),
        mean_x = m, E_h = if (ok) (om + cc * m) / (1 - pers) else NA, var_e_ols = st$var_e, VS = vs,
        VR = st$vr, VR_star = if (ok) (us_var + vs * st$var_e) / (us_var + st$var_e) else NA,
        lb_z = Box.test(z, 10, "Ljung-Box")$p.value, lb_z2 = Box.test(z^2, 10, "Ljung-Box")$p.value,
        solver = g1$solver, solver_null = g0$solver, row.names = NULL)
    }
  }
  P6$variance_channel <- do.call(rbind, gtab)

  res$part6 <- P6
  save(res, file = file.path(OUT, "Team15_result.RData"))   # interim save (overwritten at the end)
  save_tab(P6$tests, "table11_part6_confirmatory"); save_tab(P6$cirf, "table11b_part6_cirf")
  save_tab(P6$robustness, "table11c_part6_robustness"); save_tab(P6$direct, "table11d_part6_direct")
  save_tab(P6$variance_channel, "table11e_part6_variance_channel"); save_tab(P6$var_roots, "table11f_part6_var_roots")
}

# ---- Part 3 Holm family (design v6, 3-3): N2, N3, N5, N7 x 2 maturities ----------
p3 <- rbind(
  data.frame(test = "N2 s x FLAT (one-sided t)", target = part3_ols$target[part3_ols$test == "N2"],
             stat = part3_ols$t[part3_ols$test == "N2"], p = part3_ols$p_one[part3_ols$test == "N2"]),
  if (exists("n3")) data.frame(test = "N3 c_m > c_g (signed LR)", target = n3$target, stat = n3$signed_root, p = n3$p_one),
  data.frame(test = "N5 M4 vs M1 (Clark-West)", target = tab5$target[tab5$comparison == "M4 vs M1 (N5)"],
             stat = tab5$cw_t[tab5$comparison == "M4 vs M1 (N5)"], p = tab5$cw_p[tab5$comparison == "M4 vs M1 (N5)"]),
  data.frame(test = "N7 M4 vs M2 (GW uncond., one-sided)", target = tab5$target[tab5$comparison == "M4 vs M2 (N7, non-nested)"],
             stat = tab5$t_uncond[tab5$comparison == "M4 vs M2 (N7, non-nested)"],
             p = pnorm(-tab5$t_uncond[tab5$comparison == "M4 vs M2 (N7, non-nested)"])))
p3$p_holm <- p.adjust(p3$p, "holm")
# footnote: one family of 14 = part 1 spec A (6) + part 3 (8)
pa <- tab_p1[tab_p1$spec == "A", ]
all14 <- c(setNames(pa$p, paste("P1 spec A", pa$hyp, pa$target)), setNames(p3$p, paste(p3$test, p3$target)))
p3$p_holm_14 <- p.adjust(all14, "holm")[paste(p3$test, p3$target)]
res$part3 <- list(table = p3, holm14 = data.frame(test = names(all14), p = all14, p_holm_14 = p.adjust(all14, "holm"), row.names = NULL))
save_tab(p3, "table8_part3_holm"); save_tab(res$part3$holm14, "table8c_holm14_footnote")

# ---- extra figures for the report (figures 4-7) -----------------------------------
message("report figures")
COL <- c("KTB 3y <- UST 2y" = "#2a78d6", "KTB 10y <- UST 10y" = "#eb6834")   # validated categorical pair
lab_tg <- function(tg) ifelse(tg == "k3", "KTB 3y <- UST 2y", "KTB 10y <- UST 10y")
theme_r <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "grey90", linewidth = 0.3),
        legend.position = "top", legend.title = element_blank(), plot.title = element_text(face = "bold"))

# figure 4: yield levels (two panels, Korea vs US)
lv <- rbind(data.frame(panel = "3y Korea vs 2y US", date = d$date, series = "Korea", y = d$kr3y),
            data.frame(panel = "3y Korea vs 2y US", date = d$date, series = "US", y = d$us2y),
            data.frame(panel = "10y Korea vs 10y US", date = d$date, series = "Korea", y = d$kr10y),
            data.frame(panel = "10y Korea vs 10y US", date = d$date, series = "US", y = d$us10y))
lv <- lv[!is.na(lv$y) & lv$date >= START, ]; lv$panel <- factor(lv$panel, levels = c("3y Korea vs 2y US", "10y Korea vs 10y US"))
p4 <- ggplot(lv, aes(date, y, colour = series)) + geom_line(linewidth = 0.5) + facet_wrap(~ panel) +
  scale_colour_manual(values = c(Korea = "#2a78d6", US = "#eb6834")) +
  labs(x = NULL, y = "Yield (%)", title = "Figure 4. Korean and US government bond yields") + theme_r
save_fig(p4, "figure4_levels", 10, 3.6)

# figure 5: rolling 250-day spillover coefficient (dy on s)
rb <- do.call(rbind, lapply(names(TARGETS), function(tg) {
  D <- prep(tg, conds = character(0))
  b <- rollapplyr(seq_len(nrow(D)), 250, function(i) coef(lm(dy ~ s, D[i, ]))[2], fill = NA)
  data.frame(target = lab_tg(tg), date = D$date, beta = b, full = coef(base[[tg]]$model)["s"]) }))
rb <- rb[!is.na(rb$beta), ]
p5 <- ggplot(rb, aes(date, beta, colour = target)) + geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_line(linewidth = 0.6) + geom_hline(aes(yintercept = full, colour = target), linetype = "dashed", linewidth = 0.4) +
  scale_colour_manual(values = COL, breaks = names(COL)) +
  labs(x = "End of 250-day window", y = "Spillover coefficient", title = "Figure 5. Rolling 250-day spillover coefficient (dashed = full sample)") + theme_r
save_fig(p5, "figure5_rolling_beta", 10, 4)
res$rolling_beta <- rb

# figure 6: interaction coefficients with 95% HAC intervals (main vs no-trend)
cp <- tab3[tab3$test6 | tab3$term == paste0("s:", REPS["H2"]), ]
cp$label <- paste0(cp$hyp, ": ", sub("^s:|^sp:", "", cp$term), ifelse(grepl("^sp:", cp$term), " (US up days)", ""))
cp$target <- lab_tg(cp$target); cp$spec <- ifelse(cp$spec == "trend", "with s x trend (main)", "without trend")
p6 <- ggplot(cp, aes(est, label, colour = target, shape = spec)) + geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_pointrange(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se), position = position_dodge(width = 0.7), size = 0.35) +
  scale_colour_manual(values = COL, breaks = names(COL)) + scale_shape_manual(values = c(16, 1)) +
  labs(x = "Change in spillover per 1 s.d. of the condition (95% HAC interval)", y = NULL,
       title = "Figure 6. Hypothesis tests: interaction coefficients") + theme_r + guides(colour = guide_legend(nrow = 1), shape = guide_legend(nrow = 1))
save_fig(p6, "figure6_coefficients", 10, 4)

if (STAGE >= 2) {
  # figure 7: robustness of the three representative interactions
  main <- do.call(rbind, lapply(names(TARGETS), function(tg) { cf <- p1_fits[[paste(tg, "A")]]$cf   # spec A
    cf <- cf[cf$term %in% paste0("s:", REPS), ]; cf$check <- "Main"; cf$target <- tg; cf }))
  rr <- rbind(main, rob_tab[!grepl("^R2", rob_tab$check), names(main)])
  rr <- rr[grepl("^s:", rr$term) & rr$term != "s:abs_s", ]      # symmetric interactions only (s+/s- and s x |s| are in the table)
  rr$hyp <- ifelse(grepl("kr1y_gap", rr$term), "H1 (|kr1y_gap|; R7 signed)", ifelse(grepl("fut3|st_spread", rr$term), "H2 (fut3; R8 st_spread)", "H3 (VIX; R7 fx_vol)"))
  rr$target <- lab_tg(rr$target)
  rr$check[rr$check %in% c("R1 shock us10y", "R1 shock us2y")] <- "R1 swap shock (3y: US10y, 10y: US2y)"
  rr$check <- factor(rr$check, levels = rev(unique(c("Main", rr$check))))
  p7 <- ggplot(rr, aes(est, check, colour = target)) + geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.3) +
    geom_pointrange(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se), position = position_dodge(width = 0.6), size = 0.25) +
    facet_wrap(~ hyp, nrow = 1) + scale_colour_manual(values = COL, breaks = names(COL)) +
    scale_x_continuous(breaks = c(-0.1, -0.05, 0, 0.05)) + theme(panel.spacing.x = unit(1.2, "lines")) +
    labs(x = "Interaction coefficient (95% HAC interval)", y = NULL, title = "Figure 7. Robustness of the interaction coefficients") + theme_r
  save_fig(p7, "figure7_robustness", 11, 5.5)
}

# ---- paper tables 1-6 (report outline, the report outline in docs/) ---------
# Main-text tables of the paper. Built only from res, so every number equals one in the
# tables above. Files: output/tables/paper_table*.csv; list: res$paper.
message("paper tables")
pt  <- list(); tgs <- names(TARGETS); p1t <- res$part1$table
pick1 <- function(v) if (length(v)) v[1] else NA

# Table 1: descriptive statistics (targets, shocks, three conditions, shock-type shares)
v1 <- c(paste0("dy_", sapply(TARGETS, `[[`, "dy")), paste0("s_", sapply(TARGETS, `[[`, "s")), unname(REPS))
t1 <- res$desc[match(v1, res$desc$variable), c("variable", "n", "mean", "sd", "min", "median", "max")]
share_row <- function(lbl, x) data.frame(variable = lbl, n = NA, mean = x, sd = NA, min = NA, median = NA, max = NA)
n2 <- res$part3_ols[res$part3_ols$test == "N2", ]
pt$table1 <- rbind(t1,
  share_row(paste0("mon share (", tgs, ")"), res$table2b$share_mon[match(tgs, res$table2b$target)]),
  share_row(paste0("FLAT share (", tgs, ")"), n2$share[match(tgs, n2$target)]), make.row.names = FALSE)

# Table 2: baseline spillover, with the 10 bp translation and the s.d. of the daily change
t2 <- res$table2; rownames(t2) <- NULL
t2$bp_per_10bp <- 10 * t2$beta0
dy_var <- setNames(paste0("dy_", sapply(TARGETS, `[[`, "dy")), names(TARGETS))
t2$sd_dy_bp <- res$desc$sd[match(dy_var[t2$target], res$desc$variable)]
pt$table2 <- t2

# Table 3: part 1 (pre-registered), specs A and B, plus the joint Wald test per maturity
g1 <- function(tg, h, sp, col) pick1(p1t[p1t$target == tg & p1t$hyp == h & p1t$spec == sp, col])
pt$table3 <- do.call(rbind, lapply(tgs, function(tg) do.call(rbind, lapply(names(P1_TERMS), function(h)
  data.frame(target = tg, hyp = h, term = P1_TERMS[[h]],
             est_A = g1(tg, h, "A", "est"), p_A = g1(tg, h, "A", "p"), holm_A = g1(tg, h, "A", "p_holm"),
             est_B = g1(tg, h, "B", "est"), p_B = g1(tg, h, "B", "p"), holm_B = g1(tg, h, "B", "p_holm"),
             verdict = res$part1$verdict$verdict[res$part1$verdict$target == tg & res$part1$verdict$hyp == h])))))
jw <- res$part1$joint_wald
gj <- function(tg, sp, col) pick1(jw[jw$target == tg & jw$spec == sp, col])
pt$table3_joint <- do.call(rbind, lapply(tgs, function(tg)
  data.frame(target = tg, W_A = gj(tg, "A", "joint_W"), p_A = gj(tg, "A", "joint_p"), holm_A = gj(tg, "A", "joint_p_holm"),
             W_B = gj(tg, "B", "joint_W"), p_B = gj(tg, "B", "joint_p"), holm_B = gj(tg, "B", "joint_p_holm"))))

# Table 4: part 3 Holm family of 8, with the effect each test is about
eff <- function(test, tg) {
  o <- function(cmp) pick1(res$table5$r2_oos[res$table5$target == tg & res$table5$comparison == cmp])
  switch(substr(test, 1, 2),
         N2 = c("coef. s x FLAT", pick1(n2$est[n2$target == tg])),
         N3 = c("c_m - c_g", if (!is.null(res$n3)) with(res$n3[res$n3$target == tg, ], c_m - c_g) else NA),
         N5 = c("R2_OOS of M4 vs M1", o("M4 vs M1 (N5)")),
         N7 = c("R2_OOS of M4 vs M2", o("M4 vs M2 (N7, non-nested)"))) }
p3t <- res$part3$table
ef <- t(mapply(eff, p3t$test, p3t$target))
pt$table4 <- data.frame(test = p3t$test, target = p3t$target, effect = ef[, 1], effect_value = as.numeric(ef[, 2]),
                        stat = p3t$stat, p = p3t$p, p_holm = p3t$p_holm, p_holm_14 = p3t$p_holm_14, row.names = NULL)
if (!is.null(res$n3)) pt$table4_n3 <- res$n3[, c("target", "c_m", "se_c_m", "c_g", "se_c_g", "c_common")]

# Table 5: economic size in bp per 10 bp US shock (one column per maturity)
e10 <- res$econ10; t5 <- data.frame(item = unique(e10$item))
for (tg in tgs) t5[[tg]] <- e10$bp[e10$target == tg][match(t5$item, e10$item[e10$target == tg])]
pt$table5 <- t5

# Table 6: robustness of the two 10-year results (P3 s x VIX, P2 s+ x fut3). Robustness models
# R1-R9 use the symmetric fut3 interaction (s x fut3), so it gets its own column.
if (!is.null(res$robustness)) {
  rb <- res$robustness; tg6 <- "k10"
  gr <- function(chk, term, col) pick1(rb[rb$check == chk & rb$target == tg6 & rb$term == term, col])
  rrow <- function(check, vix, fp, fs) data.frame(check = check,
    vix_est = vix[1], vix_p = vix[2], vix_holm = vix[3], fut3p_est = fp[1], fut3p_p = fp[2], fut3p_holm = fp[3],
    fut3sym_est = fs[1], fut3sym_p = fs[2])
  t6 <- lapply(c("A", "B", "C", "D"), function(sp) {
    gv <- function(term) c(g1(tg6, names(P1_TERMS)[P1_TERMS == term], sp, "est"), g1(tg6, names(P1_TERMS)[P1_TERMS == term], sp, "p"),
                           g1(tg6, names(P1_TERMS)[P1_TERMS == term], sp, "p_holm"))
    rrow(paste("Part 1 spec", sp), gv(P1_TERMS[["H3"]]), gv(P1_TERMS[["H2"]]), c(NA, NA)) })
  chks <- c("R1 shock us2y", "R1 shock us3y", "R1 shock us5y", "R3 drop FOMC +-3 days", "R4 2010-2019", "R4 2020-2026",
            "R5 winsorized 1%", "R6 5-day average conditions", "R7 signed gap, fx_vol", "R8 st_spread for H2",
            "R9 sample from 2012-05-31", "R10 add s x |s|", "R11 within-year (s x year)")
  t6 <- c(t6, lapply(chks, function(ch) rrow(ch,
    c(gr(ch, "s:vix", "est"), gr(ch, "s:vix", "p"), NA), c(gr(ch, "sp:fut3_cum", "est"), gr(ch, "sp:fut3_cum", "p"), NA),
    c(gr(ch, "s:fut3_cum", "est"), gr(ch, "s:fut3_cum", "p")))))
  if (!is.null(res$r12)) for (zw in unique(res$r12$z_window)) for (sp in c("A", "B")) {
    z <- res$r12[res$r12$target == tg6 & res$r12$z_window == zw & res$r12$spec == sp, ]
    gz <- function(term) c(pick1(z$est[z$term == term]), pick1(z$p[z$term == term]), pick1(z$p_holm[z$term == term]))
    t6[[length(t6) + 1]] <- rrow(paste0("R12 fut3 z-window ", zw, " days, spec ", sp), gz("s:vix"), gz("sp:fut3_cum"), c(NA, NA))
  }
  pt$table6 <- do.call(rbind, t6)
}
res$paper <- pt
# paper_table3 is the paper's appendix table B1; paper_table4-6 are older tables not in the final paper
for (nm in names(pt)) save_tab(pt[[nm]], paste0("paper_", sub("^table3", "tableB1", nm)))

# ---- save -------------------------------------------------------------------------
res$pairs <- A
res$session <- sessionInfo()
save(res, file = file.path(OUT, "Team15_result.RData"))
message("saved ", file.path(OUT, "Team15_result.RData"))

# ============================== Part 3: paper figures and tables ==============================
# =============================================================================
# 05_paper_tables.R
# Renders the paper's figures 1-4 (output/figures/paper_figure*.svg) and all paper tables with
# their captions and notes (output/report/paper_tables.html, in paper order and numbering)
# from output/Team15_result.RData.
# Runs as Part 3 of this file, after Part 2.
# =============================================================================
load("output/Team15_result.RData")
stopifnot(!is.null(res$paper))
pt <- res$paper
OUT_HTML <- "output/report/paper_tables.html"
dir.create(dirname(OUT_HTML), recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

f  <- function(x, d = 3) ifelse(is.na(x), "\u{2013}", formatC(x, format = "f", digits = d))
fp <- function(p) ifelse(is.na(p), "\u{2013}", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))
bold_if <- function(txt, cond) ifelse(!is.na(cond) & cond, paste0("<b>", txt, "</b>"), txt)
tg_ko <- c(k3 = "3\u{B144}\u{BB3C} (\u{2190} \u{BBF8} 2\u{B144})", k10 = "10\u{B144}\u{BB3C} (\u{2190} \u{BBF8} 10\u{B144})")
tg_short_ko <- c(k3 = "3\u{B144}\u{BB3C}", k10 = "10\u{B144}\u{BB3C}")
hyp_ko <- c(H1 = "P1 \u{C815}\u{CC45} \u{AE30}\u{B300}: s \u{00D7} G", H2 = "P2 \u{C678}\u{AD6D}\u{C778} \u{C218}\u{AE09}: s\u{207A} \u{00D7} F", H3 = "P3 \u{C704}\u{D5D8}\u{D68C}\u{D53C}: s \u{00D7} V")
verdict_ko <- c("not rejected" = "\u{AE30}\u{AC01} \u{BABB} \u{D568}", "spec-dependent" = "\u{C124}\u{C815} \u{C758}\u{C874}",
                "significant (opposite sign)" = "\u{C720}\u{C758} (\u{C608}\u{CE21}\u{ACFC} \u{BC18}\u{B300} \u{BD80}\u{D638})", "significant (predicted sign)" = "\u{C720}\u{C758} (\u{C608}\u{CE21} \u{BD80}\u{D638})")

tbl <- function(head_rows, body_rows, caption, note = NULL, align = NULL) {
  paste0("<figure class='tbl'><figcaption>", caption, "</figcaption><table>",
         paste(head_rows, collapse = ""), paste(body_rows, collapse = ""), "</table>",
         if (!is.null(note)) paste0("<p class='note'>", note, "</p>"), "</figure>")
}
tr <- function(cells, tag = "td", cls = NULL) {
  cl <- if (is.null(cls)) "" else paste0(" class='", cls, "'")
  paste0("<tr", cl, ">", paste0("<", tag, ">", cells, "</", tag, ">", collapse = ""), "</tr>")
}
th_span <- function(labels, spans) paste0("<tr>", paste0("<th class='grp' colspan='", spans, "'>", labels, "</th>", collapse = ""), "</tr>")
src <- function(...) paste0("<br><span class='src'>\u{CD9C}\u{CC98}: ", paste(..., sep = ", "), "</span>")
# "source:" line under a table or figure that shows raw data (journal convention; estimation results get none)
data_src <- function(x) paste0("</p><p class='note dsrc'><span class='nlab'>\u{C790}\u{B8CC}:</span> ", x)
SRC_RATES <- "\u{D55C}\u{AD6D}\u{C740}\u{D589} \u{ACBD}\u{C81C}\u{D1B5}\u{ACC4}\u{C2DC}\u{C2A4}\u{D15C}(ECOS), \u{BBF8}\u{AD6D} \u{C5F0}\u{C900} \u{ACBD}\u{C81C}\u{C790}\u{B8CC}(FRED)"

# ---- table 1 --------------------------------------------------------------------------
t1 <- pt$table1
t1 <- t1[t1$variable %in% c("dy_kr3y", "dy_kr10y", "s_us2y", "s_us10y"), ]   # main-text variables only (11-29 trim)
lab1 <- c(dy_kr3y = "\u{AD6D}\u{ACE0}\u{CC44} 3\u{B144} \u{C77C}\u{BCC4} \u{BCC0}\u{D654} \u{0394}y (bp)", dy_kr10y = "\u{AD6D}\u{ACE0}\u{CC44} 10\u{B144} \u{C77C}\u{BCC4} \u{BCC0}\u{D654} \u{0394}y (bp)",
          s_us2y = "\u{BBF8} 2\u{B144} \u{CDA9}\u{ACA9} s (bp)", s_us10y = "\u{BBF8} 10\u{B144} \u{CDA9}\u{ACA9} s (bp)",
          abs_kr1y_gap = "|\u{AD6D}\u{ACE0}\u{CC44} 1\u{B144} \u{2212} \u{AE30}\u{C900}\u{AE08}\u{B9AC}| (%p)", fut3_cum = "\u{C678}\u{AD6D}\u{C778} 3\u{B144} \u{C120}\u{BB3C} \u{B204}\u{C801} \u{C21C}\u{B9E4}\u{C218} (250\u{C77C} z)", vix = "log VIX",
          "mon share (k3)" = "\u{D1B5}\u{D654}\u{C815}\u{CC45}\u{D615} \u{B0A0} \u{BE44}\u{C728} mon = 1 (3\u{B144}\u{BB3C} \u{C9DD})", "mon share (k10)" = "\u{D1B5}\u{D654}\u{C815}\u{CC45}\u{D615} \u{B0A0} \u{BE44}\u{C728} mon = 1 (10\u{B144}\u{BB3C} \u{C9DD})",
          "FLAT share (k3)" = "\u{B2E8}\u{AE30} \u{C8FC}\u{B3C4} \u{B0A0} \u{BE44}\u{C728} FLAT = 1 (3\u{B144}\u{BB3C} \u{C9DD})", "FLAT share (k10)" = "\u{B2E8}\u{AE30} \u{C8FC}\u{B3C4} \u{B0A0} \u{BE44}\u{C728} FLAT = 1 (10\u{B144}\u{BB3C} \u{C9DD})")
is_sh <- grepl("share", t1$variable)
t1$kurt <- res$desc$kurt[match(t1$variable, res$desc$variable)]      # kurtosis (normal = 3), from table1_descriptive
body1 <- sapply(seq_len(nrow(t1)), function(i) with(t1[i, ], tr(c(lab1[variable],
  if (is_sh[i]) c("", paste0(f(100 * mean, 1), "%"), "", "", "", "", "") else
    c(format(n, big.mark = ","), f(mean, 3), f(sd, 3), f(min, 2), f(median, 2), f(max, 2), f(kurt, 1))))))
T1 <- tbl(tr(c("\u{BCC0}\u{C218}", "N", "\u{D3C9}\u{ADE0}", "\u{D45C}\u{C900}\u{D3B8}\u{CC28}", "\u{CD5C}\u{C18C}", "\u{C911}\u{C559}\u{AC12}", "\u{CD5C}\u{B300}", "\u{CCA8}\u{B3C4}"), "th"), body1,
  "\u{D45C} 1. \u{AE30}\u{C220}\u{D1B5}\u{ACC4} (2010-01-04 ~ 2026-10-30, \u{D55C}\u{AD6D} \u{AC70}\u{B798}\u{C77C} \u{C30D})",
  paste0("\u{0394}y\u{B294} \u{D55C}\u{AD6D} t\u{C77C} \u{C885}\u{AC00} \u{2192} t+1\u{C77C} \u{C885}\u{AC00} \u{BCC0}\u{D654}, s\u{B294} \u{ADF8}\u{C0AC}\u{C774} \u{B05D}\u{B09C} \u{BBF8}\u{AD6D} \u{AC70}\u{B798}\u{C77C} \u{BCC0}\u{D654}\u{C758} \u{D569}\u{C774}\u{B2E4}. \u{CCA8}\u{B3C4}\u{B294} \u{C815}\u{ADDC}\u{BD84}\u{D3EC}\u{C5D0}\u{C11C} 3\u{C774}\u{B2E4}. ",
         src("paper_table1.csv", "table1_descriptive.csv(\u{CCA8}\u{B3C4})"), data_src(SRC_RATES)))

# ---- table 2 --------------------------------------------------------------------------
t2 <- pt$table2
body2 <- sapply(seq_len(nrow(t2)), function(i) with(t2[i, ], tr(c(tg_short_ko[target],
  paste0(f(beta0), " (", f(t_beta0, 1), ")"), paste0(f(rho), " (", f(t_rho, 1), ")"), f(r2, 3), format(n, big.mark = ","),
  f(beta_up), f(beta_down), fp(p_up_eq_down), f(bp_per_10bp, 1), f(sd_dy_bp, 1),
  paste0(f(same_day_beta), " (", f(same_day_t, 1), ")")))))
T2 <- tbl(c(th_span(c("", "\u{AE30}\u{C900} \u{BAA8}\u{D615} (1)", "\u{C0C1}\u{C2B9}\u{00B7}\u{D558}\u{B77D} \u{BD84}\u{B9AC}", "\u{D06C}\u{AE30} (bp)", "\u{AC19}\u{C740} \u{B0A0}"), c(1, 4, 3, 2, 1)),
            tr(c("\u{BAA9}\u{D45C}", "\u{03B2} (t)", "\u{03C1} (t)", "R\u{00B2}", "N", "\u{03B2}\u{207A}", "\u{03B2}\u{207B}", "\u{AC19}\u{C74C} p", "\u{BBF8} 10bp \u{CDA9}\u{ACA9}\u{C758} \u{C804}\u{C774}", "\u{0394}y \u{D45C}\u{C900}\u{D3B8}\u{CC28}", "\u{0394}y(t) \u{ACC4}\u{C218} (t)"), "th")),
  body2, "\u{D45C} 2. \u{AE30}\u{C900} \u{C804}\u{C774}: \u{BBF8}\u{AD6D} \u{AE08}\u{B9AC} \u{CDA9}\u{ACA9}\u{C758} \u{B2E4}\u{C74C} \u{B0A0} \u{AD6D}\u{ACE0}\u{CC44} \u{C804}\u{C774}",
  paste0("\u{C2DD} (1): \u{0394}y(t+1) = \u{03B1} + \u{03B2} s(t) + \u{03C1} \u{0394}y(t) + \u{03B4}\u{2032}D(t) + e(t+1). 3\u{B144}\u{BB3C}\u{C740} \u{BBF8} 2\u{B144}, 10\u{B144}\u{BB3C}\u{C740} \u{BBF8} 10\u{B144} \u{CDA9}\u{ACA9}. D\u{B294} \u{B124} \u{B354}\u{BBF8}(\u{D55C}\u{AD6D} \u{D734}\u{C7A5}, \u{BBF8}\u{AD6D} \u{D734}\u{C7A5}, FOMC, \u{AE08}\u{D1B5}\u{C704}). \u{AD04}\u{D638} \u{C548}\u{C740} Newey\u{2013}West(\u{C2DC}\u{CC28} 9) t\u{AC12}. \u{03B2}\u{207A}\u{00B7}\u{03B2}\u{207B}\u{B294} \u{C0C1}\u{C2B9}\u{00B7}\u{D558}\u{B77D} \u{CDA9}\u{ACA9}\u{C758} \u{ACC4}\u{C218}. \u{D06C}\u{AE30} \u{CE78}\u{C740} \u{BBF8}\u{AD6D} 10bp \u{CDA9}\u{ACA9}\u{C774} \u{B2E4}\u{C74C} \u{B0A0} \u{AD6D}\u{ACE0}\u{CC44}\u{B97C} \u{C6C0}\u{C9C1}\u{C774}\u{B294} \u{D06C}\u{AE30}(10\u{03B2})\u{C640} \u{AD6D}\u{ACE0}\u{CC44} \u{C77C}\u{BCC4} \u{BCC0}\u{D654}\u{C758} \u{D45C}\u{C900}\u{D3B8}\u{CC28}\u{B2E4}(bp). ",
         "'\u{AC19}\u{C74C} p'\u{B294} \u{03B2}\u{207A} = \u{03B2}\u{207B}\u{C758} HAC Wald \u{AC80}\u{C815}. ",
         "'\u{AC19}\u{C740} \u{B0A0}'\u{C740} \u{D55C}\u{AD6D} t\u{C77C} \u{BCC0}\u{D654} \u{0394}y(t)\u{B97C} s(t)\u{C5D0} \u{D68C}\u{ADC0}\u{D55C} \u{ACC4}\u{C218}\u{B2E4}. \u{BBF8}\u{AD6D} \u{AE08}\u{B9AC}\u{B294} \u{B274}\u{C695} \u{C624}\u{D6C4} 3\u{C2DC} 30\u{BD84} \u{BB34}\u{B835} \u{AC12}\u{C774}\u{B77C} s(t)\u{C758} \u{C77C}\u{BD80}\u{B294} \u{D55C}\u{AD6D} t\u{C77C} \u{C7A5}\u{C911}\u{C5D0} \u{C77C}\u{C5B4}\u{B09C}\u{B2E4}(3.2\u{C808}).",
         src("paper_table2.csv")))

# ---- table 3 (paper table B1) --------------------------------------------------------------------------
t3 <- pt$table3; j3 <- pt$table3_joint
body3 <- unlist(lapply(names(tg_ko), function(tg) {
  d <- t3[t3$target == tg, ]
  c(tr(c(paste0("<b>", tg_ko[tg], "</b>"), rep("", 7)), cls = "sec"),
    sapply(seq_len(nrow(d)), function(i) with(d[i, ], tr(c(hyp_ko[hyp],
      bold_if(f(est_A), holm_A < 0.05), fp(p_A), bold_if(fp(holm_A), holm_A < 0.05),
      bold_if(f(est_B), holm_B < 0.05), fp(p_B), bold_if(fp(holm_B), holm_B < 0.05), verdict_ko[verdict])))),
    with(j3[j3$target == tg, ], tr(c("\u{ACB0}\u{D569} Wald \u{03C7}\u{00B2}(3): \u{C138} \u{ACC4}\u{C218} = 0",
      f(W_A, 2), fp(p_A), fp(holm_A), f(W_B, 2), fp(p_B), fp(holm_B), ""), cls = "joint")))
}))
T3 <- tbl(c(th_span(c("", "\u{C124}\u{C815} 1: \u{CD94}\u{C138} \u{C788}\u{C74C}", "\u{C124}\u{C815} 2: \u{CD94}\u{C138} \u{C5C6}\u{C74C}", ""), c(1, 3, 3, 1)),
            tr(c("\u{AC00}\u{C124} (\u{C608}\u{CE21} \u{BD80}\u{D638} +)", "\u{ACC4}\u{C218}", "p", "Holm p", "\u{ACC4}\u{C218}", "p", "Holm p", "\u{D310}\u{C815}"), "th")),
  body3, "\u{D45C} 4. \u{C0AC}\u{C804} \u{AC00}\u{C124}: \u{C2DC}\u{C7A5} \u{C870}\u{AC74}\u{C5D0} \u{B530}\u{B978} \u{C804}\u{C774} \u{CC28}\u{C774}",
  paste0("\u{C2DD} (4)\u{C758} \u{C0C1}\u{D638}\u{C791}\u{C6A9} \u{ACC4}\u{C218}. \u{C870}\u{AC74}\u{C740} \u{D45C}\u{C900}\u{D654}\u{D588}\u{C73C}\u{BBC0}\u{B85C} \u{ACC4}\u{C218}\u{B294} \u{C870}\u{AC74} 1 \u{D45C}\u{C900}\u{D3B8}\u{CC28}\u{B2F9} \u{C804}\u{C774} \u{ACC4}\u{C218}\u{C758} \u{BCC0}\u{D654}\u{B2E4}. P2\u{B294} s\u{B97C} \u{C0C1}\u{C2B9}(s\u{207A})\u{00B7}\u{D558}\u{B77D}(s\u{207B})\u{C73C}\u{B85C} \u{B098}\u{B208} \u{C2DD}\u{C5D0}\u{C11C} s\u{207A} \u{D56D}\u{C774}\u{B2E4}. ",
         "\u{C608}\u{CE21} \u{BD80}\u{D638}\u{B294} +\u{B85C} \u{C815}\u{D588}\u{C9C0}\u{B9CC} \u{C804}\u{C774}\u{B97C} \u{D0A4}\u{C6B0}\u{B294} \u{ACBD}\u{B85C}\u{C640} \u{C904}\u{C774}\u{B294} \u{ACBD}\u{B85C}\u{AC00} \u{BAA8}\u{B450} \u{C788}\u{C5B4} \u{AC80}\u{C815}\u{C740} \u{C591}\u{CE21}\u{C774}\u{B2E4}. Newey\u{2013}West(\u{C2DC}\u{CC28} 9). Holm\u{C740} \u{C124}\u{C815}\u{B9C8}\u{B2E4} 6\u{AC1C} \u{AC80}\u{C815}(\u{AC00}\u{C124} 3 \u{00D7} \u{B9CC}\u{AE30} 2)\u{C5D0} \u{C801}\u{C6A9}\u{D55C}\u{B2E4}. \u{AD75}\u{AC8C} = Holm p < 0.05. ",
         "\u{D310}\u{C815} \u{ADDC}\u{CE59}: \u{C124}\u{C815} 1\u{00B7}2 \u{BAA8}\u{B450} \u{D1B5}\u{ACFC}\u{D558}\u{BA74} '\u{C720}\u{C758}', \u{D558}\u{B098}\u{B9CC} \u{D1B5}\u{ACFC}\u{D558}\u{BA74} '\u{C124}\u{C815} \u{C758}\u{C874}'. ",
         "\u{ACB0}\u{D569} Wald \u{D589}\u{C758} \u{ACC4}\u{C218} \u{CE78}\u{C740} \u{03C7}\u{00B2} \u{D1B5}\u{ACC4}\u{B7C9}\u{C774}\u{ACE0}, Holm\u{C740} \u{B9CC}\u{AE30} 2\u{AC1C}\u{C5D0} \u{C801}\u{C6A9}\u{D55C}\u{B2E4}.", src("paper_tableB1.csv", "paper_tableB1_joint.csv")))

# ---- old table 4 (not in the paper; kept for the earlier draft, not written to the html) --------------------------------------------------------------------------
t4 <- pt$table4; n3 <- pt$table4_n3
test_ko <- c(N2 = "N2 s \u{00D7} FLAT > 0 (\u{B2E8}\u{CE21} t)", N3 = "N3 c_m > c_g (\u{BD80}\u{D638} \u{BD99}\u{C778} LR)",
             N5 = "N5 M4 vs M1 (Clark\u{2013}West)", N7 = "N7 M4 vs M2 (GW \u{BB34}\u{C870}\u{AC74}\u{BD80}, \u{B2E8}\u{CE21})")
eff_ko <- c(N2 = "s \u{00D7} FLAT \u{ACC4}\u{C218}", N3 = "c_m \u{2212} c_g", N5 = "R\u{00B2}_OOS", N7 = "R\u{00B2}_OOS")
efmt <- function(code, x) if (code %in% c("N5", "N7")) paste0(f(100 * x, 2), "%") else f(x, 3)
codes <- unique(substr(t4$test, 1, 2))
body4 <- sapply(codes, function(cd) {
  cells <- c(test_ko[cd], eff_ko[cd])
  for (tg in names(tg_ko)) { r <- t4[substr(t4$test, 1, 2) == cd & t4$target == tg, ]
    cells <- c(cells, efmt(cd, r$effect_value), f(r$stat, 2), fp(r$p), bold_if(fp(r$p_holm), r$p_holm < 0.05)) }
  tr(cells) })
n3txt <- if (!is.null(n3)) paste0("N3\u{C758} \u{C131}\u{ACA9}\u{BCC4} c: 10\u{B144}\u{BB3C} c_m ", f(n3$c_m[n3$target == "k10"], 2), " (", f(n3$se_c_m[n3$target == "k10"], 2), "), c_g ",
  f(n3$c_g[n3$target == "k10"], 2), " (", f(n3$se_c_g[n3$target == "k10"], 2), "); 3\u{B144}\u{BB3C} c_m ", f(n3$c_m[n3$target == "k3"], 2),
  ", c_g ", f(n3$c_g[n3$target == "k3"], 2), ". ") else ""
T4 <- tbl(c(th_span(c("", "", "3\u{B144}\u{BB3C}", "10\u{B144}\u{BB3C}"), c(1, 1, 4, 4)),
            tr(c("\u{AC80}\u{C815} (\u{BBF8}\u{B9AC} \u{C815}\u{D55C} \u{C608}\u{CE21})", "\u{D6A8}\u{ACFC} \u{C9C0}\u{D45C}", "\u{D6A8}\u{ACFC}", "\u{D1B5}\u{ACC4}\u{B7C9}", "p", "Holm p", "\u{D6A8}\u{ACFC}", "\u{D1B5}\u{ACC4}\u{B7C9}", "p", "Holm p"), "th")),
  body4, "\u{D45C} 5. \u{CDA9}\u{ACA9} \u{C131}\u{ACA9}: \u{BBF8}\u{B9AC} \u{ACE0}\u{C815}\u{D55C} \u{AC80}\u{C815} 8\u{AC1C}",
  paste0("mon = 1\u{C740} \u{BBF8}\u{AD6D} \u{AE08}\u{B9AC} \u{BCC0}\u{D654}\u{C640} \u{AC19}\u{C740} \u{B0A0} NASDAQ \u{C218}\u{C775}\u{B960}\u{C758} \u{BD80}\u{D638}\u{AC00} \u{BC18}\u{B300}\u{C778} \u{B0A0}(\u{D1B5}\u{D654}\u{C815}\u{CC45}\u{D615}, Hoek, Kamin & Yoldas 2022\u{C758} \u{C77C}\u{BCC4} \u{ADFC}\u{C0AC}), ",
         "FLAT = 1\u{C740} |\u{0394}\u{BBF8} 2\u{B144}| > |\u{0394}\u{BBF8} 10\u{B144}|\u{C778} \u{B0A0}\u{C774}\u{B2E4}. N3\u{B294} GARCH(1,1)-X \u{BD84}\u{C0B0}\u{C2DD}\u{C5D0} s\u{00B2}\u{00B7}mon\u{ACFC} s\u{00B2}\u{00B7}(1 \u{2212} mon)\u{C744} \u{B123}\u{C740} \u{BAA8}\u{D615}(Student-t). ",
         "N5\u{00B7}N7\u{C758} R\u{00B2}_OOS = 1 \u{2212} MSFE(M4)/MSFE(\u{BE44}\u{AD50} \u{BAA8}\u{D615}), 1,000\u{C77C} \u{B864}\u{B9C1}. M1 = \u{AE30}\u{C900}, M2 = M1 + \u{C870}\u{AC74} 3\u{AC1C}, M4 = M1 + mon. ",
         "Holm\u{C740} 8\u{AC1C} \u{AC80}\u{C815}(4 \u{00D7} \u{B9CC}\u{AE30} 2)\u{C5D0} \u{D568}\u{AED8} \u{C801}\u{C6A9}\u{D55C}\u{B2E4}. \u{AD75}\u{AC8C} = Holm p < 0.05. ", n3txt,
         "1\u{BD80}(\u{C124}\u{C815} A) 6\u{AC1C}\u{C640} \u{D569}\u{CE5C} 14\u{AC1C} Holm\u{C5D0}\u{C11C}\u{B3C4} 10\u{B144}\u{BB3C} N2(", fp(t4$p_holm_14[substr(t4$test, 1, 2) == "N2" & t4$target == "k10"]),
         ")\u{C640} N5(", fp(t4$p_holm_14[substr(t4$test, 1, 2) == "N5" & t4$target == "k10"]), ")\u{B294} \u{D1B5}\u{ACFC}\u{D55C}\u{B2E4}.",
         src("paper_table4.csv", "paper_table4_n3.csv")))

# ---- old table 5 (not in the paper; kept for the earlier draft, not written to the html) --------------------------------------------------------------------------
t5 <- pt$table5
item_ko <- c("baseline: 10 bp US shock" = "\u{AE30}\u{C900} \u{C804}\u{C774} (\u{BBF8} 10bp \u{CDA9}\u{ACA9})",
             "change per +1 s.d. of H1 (spec A)" = "P1 |kr1y_gap| +1 \u{D45C}\u{C900}\u{D3B8}\u{CC28}\u{C77C} \u{B54C} \u{BCC0}\u{D654}",
             "change per +1 s.d. of H2 (spec A)" = "P2 \u{C678}\u{AD6D}\u{C778} \u{C120}\u{BB3C} +1 \u{D45C}\u{C900}\u{D3B8}\u{CC28}\u{C77C} \u{B54C} \u{BCC0}\u{D654} (\u{BBF8} \u{AE08}\u{B9AC} \u{C0C1}\u{C2B9}\u{C77C})",
             "change per +1 s.d. of H3 (spec A)" = "P3 log VIX +1 \u{D45C}\u{C900}\u{D3B8}\u{CC28}\u{C77C} \u{B54C} \u{BCC0}\u{D654}",
             "growth-type day (mon = 0)" = "\u{C131}\u{C7A5}\u{D615} \u{B0A0} (mon = 0)", "monetary-type day (mon = 1)" = "\u{D1B5}\u{D654}\u{C815}\u{CC45}\u{D615} \u{B0A0} (mon = 1)",
             "s.d. of daily KTB change" = "\u{CC38}\u{ACE0}: \u{AD6D}\u{ACE0}\u{CC44} \u{C77C}\u{BCC4} \u{BCC0}\u{D654}\u{C758} \u{D45C}\u{C900}\u{D3B8}\u{CC28}")
ord5 <- c(1, 5, 6, 2, 4, 3, 7)
body5 <- sapply(ord5, function(i) with(t5[i, ], tr(c(item_ko[item], f(k3, 2), f(k10, 2)), cls = if (i == 7) "ref" else NULL)))
T5 <- tbl(tr(c("\u{BBF8}\u{AD6D} \u{AE08}\u{B9AC} 10bp \u{CDA9}\u{ACA9}\u{C77C} \u{B54C} \u{B2E4}\u{C74C} \u{B0A0} \u{AD6D}\u{ACE0}\u{CC44} \u{BCC0}\u{D654} (bp)", "3\u{B144}\u{BB3C}", "10\u{B144}\u{BB3C}"), "th"), body5,
  "\u{D45C} 6. \u{ACBD}\u{C81C}\u{C801} \u{D06C}\u{AE30}",
  paste0("\u{AE30}\u{C900} \u{C804}\u{C774} = 10 \u{00D7} \u{03B2}(\u{D45C} 2). \u{C131}\u{C7A5}\u{D615}\u{00B7}\u{D1B5}\u{D654}\u{C815}\u{CC45}\u{D615} = 10 \u{00D7} \u{AC01} \u{B0A0}\u{C758} \u{C804}\u{C774} \u{ACC4}\u{C218}(s \u{00D7} mon\u{C744} \u{B123}\u{C740} \u{C2DD} N1. \u{D6A8}\u{ACFC}\u{B97C} \u{BCF8} \u{B4A4} \u{C815}\u{D55C} \u{C2DD}\u{C774}\u{B77C} \u{D655}\u{C99D} \u{AC80}\u{C815}\u{C5D0}\u{B294} \u{C4F0}\u{C9C0} \u{C54A}\u{B294}\u{B2E4}). ",
         "\u{C870}\u{AC74} \u{D589} = 10 \u{00D7} \u{C0C1}\u{D638}\u{C791}\u{C6A9} \u{ACC4}\u{C218}(\u{C124}\u{C815} A, \u{D45C} 4). \u{C870}\u{AC74} \u{D6A8}\u{ACFC}\u{C640} \u{C131}\u{ACA9} \u{D6A8}\u{ACFC}\u{C758} \u{D06C}\u{AE30} \u{BE44}\u{AD50}\u{B294} \u{AC80}\u{C815}\u{C774} \u{C544}\u{B2C8}\u{B2E4}(\u{C9C1}\u{C811} \u{BE44}\u{AD50} N7\u{C740} \u{D45C} 5).",
         src("paper_table5.csv")))

# ---- old table 6 (not in the paper; kept for the earlier draft, not written to the html) --------------------------------------------------------------------------
t6 <- pt$table6
chk_ko <- function(x) {
  m <- c("Part 1 spec A" = "\u{BCF8} \u{C124}\u{C815} A (trend)", "Part 1 spec B" = "\u{C124}\u{C815} B (trend \u{C5C6}\u{C74C})",
         "Part 1 spec C" = "\u{C124}\u{C815} C (A + mon \u{D1B5}\u{C81C})", "Part 1 spec D" = "\u{C124}\u{C815} D (B + mon \u{D1B5}\u{C81C})",
         "R1 shock us2y" = "R1 \u{CDA9}\u{ACA9}\u{C744} \u{BBF8} 2\u{B144}\u{C73C}\u{B85C}", "R1 shock us3y" = "R1 \u{CDA9}\u{ACA9}\u{C744} \u{BBF8} 3\u{B144}\u{C73C}\u{B85C}", "R1 shock us5y" = "R1 \u{CDA9}\u{ACA9}\u{C744} \u{BBF8} 5\u{B144}\u{C73C}\u{B85C}",
         "R3 drop FOMC +-3 days" = "R3 FOMC \u{00B1}3\u{C77C} \u{C81C}\u{C678}", "R4 2010-2019" = "R4 2010\u{2013}2019 (trend \u{C5C6}\u{C74C})",
         "R4 2020-2026" = "R4 2020\u{2013}2026 (trend \u{C5C6}\u{C74C})", "R5 winsorized 1%" = "R5 1% \u{C708}\u{C800}\u{D654}",
         "R6 5-day average conditions" = "R6 \u{C870}\u{AC74} 5\u{C77C} \u{D3C9}\u{ADE0}", "R7 signed gap, fx_vol" = "R7 \u{BD80}\u{D638} \u{C788}\u{B294} gap, VIX \u{B300}\u{C2E0} \u{D658}\u{C728} \u{BCC0}\u{B3D9}\u{C131}",
         "R8 st_spread for H2" = "R8 H2 \u{C870}\u{AC74}\u{C744} st_spread\u{B85C}", "R9 sample from 2012-05-31" = "R9 2012-05-31 \u{C774}\u{D6C4}",
         "R10 add s x |s|" = "R10 s \u{00D7} |s| \u{CD94}\u{AC00}", "R11 within-year (s x year)" = "R11 \u{C5F0}\u{B3C4} \u{B0B4} (s \u{00D7} \u{C5F0}\u{B3C4}, trend \u{C5C6}\u{C74C})")
  out <- m[x]; z <- grepl("^R12", x)
  out[z] <- sub("R12 fut3 z-window (\\d+) days, spec (.)", "R12 fut3 z \u{CC3D} \\1\u{C77C}, \u{C124}\u{C815} \\2", x[z]); unname(out) }
pc <- function(p, h) ifelse(is.na(p), "\u{2013}", ifelse(is.na(h), fp(p), paste0(fp(p), " (", bold_if(fp(h), h < 0.05), ")")))
body6 <- sapply(seq_len(nrow(t6)), function(i) with(t6[i, ], tr(c(chk_ko(check),
  f(vix_est), pc(vix_p, vix_holm), f(fut3p_est), pc(fut3p_p, fut3p_holm), f(fut3sym_est), pc(fut3sym_p, NA)),
  cls = if (i == 1) "main" else NULL)))
T6 <- tbl(c(th_span(c("", "P3: s \u{00D7} log VIX", "P2: s\u{207A} \u{00D7} fut3", "\u{CC38}\u{ACE0}: s \u{00D7} fut3 (\u{B300}\u{CE6D})"), c(1, 2, 2, 2)),
            tr(c("\u{C124}\u{C815} (10\u{B144}\u{BB3C})", "\u{ACC4}\u{C218}", "p (Holm)", "\u{ACC4}\u{C218}", "p (Holm)", "\u{ACC4}\u{C218}", "p"), "th")),
  body6, "\u{D45C} 8. \u{AC15}\u{AC74}\u{C131}: 10\u{B144}\u{BB3C}\u{C758} \u{B450} \u{C870}\u{AC74} \u{D6A8}\u{ACFC}",
  paste0("\u{AD04}\u{D638} \u{C548} Holm p\u{B294} \u{D574}\u{B2F9} \u{C124}\u{C815}\u{C758} 1\u{BD80} 6\u{AC1C} \u{AC80}\u{C815} \u{BB36}\u{C74C} \u{AE30}\u{C900}\u{C774}\u{BA70}, 1\u{BD80} \u{C124}\u{C815}\u{ACFC} R12\u{C5D0}\u{B9CC} \u{C788}\u{B2E4}. R1\u{2013}R9\u{B294} fut3\u{B97C} \u{B300}\u{CE6D}(s \u{00D7} fut3)\u{C73C}\u{B85C} \u{B123}\u{C740} \u{C2DD}\u{C774}\u{B77C} s\u{207A} \u{D56D}\u{C774} \u{C5C6}\u{B2E4}. ",
         "R1\u{C758} \u{BBF8} 2\u{B144} \u{CDA9}\u{ACA9}\u{C740} 10\u{B144}\u{BB3C}\u{C5D0} \u{C9E7}\u{C740} \u{B9CC}\u{AE30} \u{CDA9}\u{ACA9}\u{C744} \u{B123}\u{C740} \u{AC83}\u{C774}\u{B2E4}. 3\u{B144}\u{BB3C}\u{C740} Holm\u{C744} \u{C801}\u{C6A9}\u{D55C} \u{C124}\u{C815}(1\u{BD80}, R12)\u{C5D0}\u{C11C} \u{D1B5}\u{ACFC}\u{D558}\u{B294} \u{C870}\u{AC74} \u{D6A8}\u{ACFC}\u{AC00} \u{C5C6}\u{B2E4}. \u{BCF4}\u{C815} \u{C5C6}\u{B294} \u{AC15}\u{AC74}\u{C131} \u{C2DD}\u{C5D0}\u{C11C}\u{B294} 2010\u{2013}2019\u{B144}\u{C758} s \u{00D7} fut3(\u{2212}0.091, p < 0.001)\u{C774} \u{C720}\u{C77C}\u{D558}\u{AC8C} \u{AC15}\u{D558}\u{B2E4}.",
         src("paper_table6.csv")))

# ---- figure 1: timing diagram (SVG) ---------------------------------------------------
# Panel (a) a normal day, panel (b) the real holiday case stored by 02_analysis.R
# (res$alignment_case, checked there with stopifnot).
ac <- res$alignment_case
us_days <- seq(ac$date, ac$date1 - 1, by = "day")
us_days <- us_days[!format(us_days, "%u") %in% c("6", "7")]          # US weekdays t <= d < t+1
stopifnot(length(us_days) == ac$n_us)
kr_gap <- seq(ac$date + 1, ac$date1 - 1, by = "day"); kr_gap <- kr_gap[!format(kr_gap, "%u") %in% c("6", "7")]
wd <- function(d) c("\u{C6D4}", "\u{D654}", "\u{C218}", "\u{BAA9}", "\u{AE08}", "\u{D1A0}", "\u{C77C}")[as.integer(format(d, "%u"))]
md <- function(d) paste0(as.integer(format(d, "%m")), "/", as.integer(format(d, "%d")))
sg <- function(x) sprintf("%+.1f", x)
KR <- "#2a78d6"; US <- "#eb6834"; INK <- "#141413"; MUTE <- "#5b5a55"
tx <- function(x, y, s, size = 13, weight = 400, fill = INK, anchor = "middle")
  sprintf("<text x='%g' y='%g' text-anchor='%s' font-size='%g' font-weight='%d' fill='%s'>%s</text>", x, y, anchor, size, weight, fill, s)
bx <- function(x, y, w, h, col, fillc) sprintf("<rect x='%g' y='%g' width='%g' height='%g' rx='5' fill='%s' stroke='%s' stroke-width='1.2'/>", x, y, w, h, fillc, col)
ytx <- function(x, y, s, size = 14) sprintf("<text x='%g' y='%g' text-anchor='middle' font-size='%g' font-weight='400' fill='%s' transform='rotate(-90 %g %g)'>%s</text>", x, y, size, MUTE, x, y, s)
ln <- function(x1, y1, x2, y2, col = INK, w = 1.2, dash = NULL, arrow = FALSE)
  sprintf("<line x1='%g' y1='%g' x2='%g' y2='%g' stroke='%s' stroke-width='%g'%s%s/>", x1, y1, x2, y2, col, w,
          if (is.null(dash)) "" else paste0(" stroke-dasharray='", dash, "'"), if (arrow) " marker-end='url(#ar)'" else "")
brk <- function(x1, x2, y, up = FALSE) { d <- if (up) -12 else 12
  sprintf("<path d='M%g,%g L%g,%g L%g,%g L%g,%g' fill='none' stroke='%s' stroke-width='1.4'/>", x1, y, x1, y + d, x2, y + d, x2, y, INK) }
box2 <- function(x, y, w, col, fillc, l1, l2)    # two-line box, 60 high
  paste0(bx(x, y, w, 60, col, fillc), tx(x + w / 2, y + 26, l1, 16, 700, col), tx(x + w / 2, y + 49, l2, 15, 400, col))
# sizes in viewBox units: the figure is the text width (~504 pt) in the paper, so 15 ~ 7.5 pt, 16 ~ 8 pt and 17 ~ 8.5 pt (all four figures)
nb <- length(us_days); ux0 <- 330; uw <- (420 - 16 * (nb - 1)) / nb
svg1 <- paste0(
  "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 1000 505' font-family=\"'Noto Serif KR','AppleMyungjo',serif\">",
  "<defs><marker id='ar' markerWidth='8' markerHeight='8' refX='7' refY='4' orient='auto'><path d='M0,0 L8,4 L0,8 z' fill='", MUTE, "'/></marker></defs>",
  "<rect width='1000' height='505' fill='#ffffff'/>",
  # panel (a)
  tx(20, 26, "(a) \u{BCF4}\u{D1B5}\u{C758} \u{D558}\u{B8E8}", 17, 700, INK, "start"),
  tx(40, 62, "\u{D1B5}\u{C81C}: \u{C804}\u{B0A0} \u{BCC0}\u{D654} \u{0394}y(t), \u{B354}\u{BBF8} D(t)", 16, 700, INK, "start"),
  tx(40, 85, "\u{D55C}\u{AD6D} t\u{C77C} \u{B9C8}\u{AC10} \u{B54C} \u{C54C}\u{B824}\u{C9C4} \u{AC12}", 15, 400, MUTE, "start"),
  ln(250, 94, 250, 122, MUTE, 1.2, "4 3"),
  tx(620, 62, "\u{CDA9}\u{ACA9} s(t) = \u{BBF8}\u{AD6D} \u{AE08}\u{B9AC} \u{BCC0}\u{D654} (bp)", 16, 700),
  tx(620, 85, "\u{D55C}\u{AD6D} t\u{C77C} \u{B9C8}\u{AC10} \u{B4A4} \u{B05D}\u{B09C} \u{BBF8}\u{AD6D} \u{AC70}\u{B798}\u{C77C}\u{C758} \u{D569}", 15, 400, MUTE),
  ln(30, 184, 975, 184, INK, 1.5, arrow = TRUE),
  box2(40, 124, 210, KR, "#eef4fc", "\u{D55C}\u{AD6D} t\u{C77C} \u{B9C8}\u{AC10}", "\u{C885}\u{AC00} y(t)"),
  box2(400, 124, 280, US, "#fdf1eb", "\u{BBF8}\u{AD6D} d\u{C77C} \u{C7A5}", "\u{D55C}\u{AD6D} \u{C2DC}\u{AC04}\u{C73C}\u{B85C} \u{BC24}"),
  box2(760, 124, 200, KR, "#eef4fc", "\u{D55C}\u{AD6D} t+1\u{C77C} \u{B9C8}\u{AC10}", "\u{C885}\u{AC00} y(t+1)"),
  brk(145, 860, 192), tx(500, 234, "\u{BAA9}\u{D45C} \u{0394}y(t+1) = y(t+1) \u{2212} y(t) (bp)", 16, 700),
  # divider
  ln(20, 258, 980, 258, "#d9d8d2", 1),
  # panel (b)
  tx(20, 292, paste0("(b) \u{D55C}\u{AD6D} \u{D734}\u{C7A5}\u{C774} \u{B080} \u{C2E4}\u{C81C} \u{C0AC}\u{B840}: ", format(ac$date, "%Y"), "\u{B144} ", md(ac$date), " \u{2192} ", md(ac$date1)), 17, 700, INK, "start"),
  tx(540, 326, paste0("s(t) = \u{BBF8} 2\u{B144} \u{AE08}\u{B9AC} ", md(max(us_days)), " \u{C885}\u{AC00} \u{2212} ", md(min(us_days) - 1), " \u{C885}\u{AC00} = ", sg(ac$s_us2y), "bp"), 16, 700),
  tx(540, 350, paste0("\u{BBF8}\u{AD6D} \u{AC70}\u{B798}\u{C77C} ", nb, "\u{AC1C} \u{BCC0}\u{D654}\u{C758} \u{D569}. \u{D55C}\u{AD6D}\u{C740} ",
                      if (length(kr_gap)) paste0(md(min(kr_gap)), "\u{2013}", md(max(kr_gap)), " \u{D734}\u{C7A5}") else "\u{D734}\u{C7A5} \u{C5C6}\u{C74C}", " (\u{D734}\u{C7A5} \u{B354}\u{BBF8} = 1)"), 15, 400, MUTE),
  brk(ux0, ux0 + 420, 372, up = TRUE),
  ln(30, 436, 975, 436, INK, 1.5, arrow = TRUE),
  box2(40, 376, 210, KR, "#eef4fc", paste0("\u{D55C}\u{AD6D} ", md(ac$date), "(", wd(ac$date), ")"), "\u{C885}\u{AC00}"),
  paste0(sapply(seq_len(nb), function(i) { x <- ux0 + (i - 1) * (uw + 16)
    box2(x, 376, uw, US, "#fdf1eb", paste0(md(us_days[i]), "(", wd(us_days[i]), ")"), "\u{BBF8}\u{AD6D} \u{C7A5}") }), collapse = ""),
  box2(790, 376, 170, KR, "#eef4fc", paste0("\u{D55C}\u{AD6D} ", md(ac$date1), "(", wd(ac$date1), ")"), "\u{C885}\u{AC00}"),
  brk(145, 875, 444), tx(510, 488, paste0("\u{0394}y(t+1) \u{AD6D}\u{ACE0}\u{CC44} 3\u{B144} = ", sg(ac$dy_kr3y), "bp (", md(ac$date), " \u{C885}\u{AC00} \u{2192} ", md(ac$date1), " \u{C885}\u{AC00})"), 16, 700),
  "</svg>")
FIG1_SVG <- "output/figures/paper_figure1_timing.svg"
writeLines(svg1, FIG1_SVG, useBytes = TRUE)
F1 <- paste0("<figure class='fig'><figcaption>\u{ADF8}\u{B9BC} 1. \u{C790}\u{B8CC}\u{C758} \u{C2DC}\u{C810} \u{C815}\u{B82C}</figcaption>",
             "<img src='../figures/paper_figure1_timing.svg'><p class='note'>",
             "\u{BBF8}\u{AD6D} \u{AE08}\u{B9AC}\u{B294} \u{B274}\u{C695} \u{C624}\u{D6C4} 3\u{C2DC} 30\u{BD84} \u{BB34}\u{B835} \u{AC12}\u{C774}\u{C5B4}\u{C11C}, (a)\u{C758} \u{BBF8}\u{AD6D} \u{C7A5} \u{BCC0}\u{D654} \u{C911} \u{C544}\u{C2DC}\u{C544} \u{C2DC}\u{AC04}\u{B300} \u{C55E}\u{BD80}\u{BD84}\u{C740} \u{D55C}\u{AD6D} t\u{C77C} \u{C7A5}\u{C911}\u{ACFC} \u{ACB9}\u{CE5C}\u{B2E4}(3.2\u{C808}). ",
             "\u{BBF8}\u{AD6D} \u{D734}\u{C7A5}\u{C77C}\u{C740} \u{ADF8}\u{B0A0} \u{BCC0}\u{D654}\u{AC00} 0\u{C73C}\u{B85C} \u{B4E4}\u{C5B4}\u{AC00}\u{ACE0}, \u{C790}\u{B8CC}\u{AC00} \u{C5C6}\u{B294} \u{B0A0}\u{C758} \u{AC12}\u{C740} \u{BA54}\u{C6CC} \u{B123}\u{C9C0} \u{C54A}\u{B294}\u{B2E4}. (b)\u{B294} \u{D45C}\u{BCF8}\u{C5D0} \u{C2E4}\u{C81C}\u{B85C} \u{C788}\u{B294} \u{C5F0}\u{D734} \u{AD6C}\u{AC04}\u{C758} \u{C815}\u{B82C} \u{C0AC}\u{B840}\u{B2E4}. \u{BD80}\u{B85D} B\u{C758} \u{C870}\u{AC74} \u{BCC0}\u{C218}\u{B3C4} \u{D55C}\u{AD6D} t\u{C77C} \u{B9C8}\u{AC10} \u{B54C} \u{C54C}\u{B824}\u{C9C4} \u{AC12}\u{B9CC} \u{C0AC}\u{C6A9}\u{D55C}\u{B2E4}.", src("paper_figure1_timing.svg (05_paper_tables.R\u{AC00} \u{C0DD}\u{C131})"), data_src(SRC_RATES), "</p></figure>")

# ---- figure 2 ------------------------------------------------------------------------
# Redrawn as SVG from res$rolling_beta (the same series as figure5_rolling_beta.png) so the
# paper figure has Korean labels and no title inside the image.
rb <- res$rolling_beta
rb$tg <- ifelse(grepl("3y", rb$target), "k3", "k10")
X0 <- 78; X1 <- 975; Y0 <- 52; Y1 <- 352; YMAX <- 0.7
d0 <- as.numeric(as.Date("2011-01-01")); d1 <- as.numeric(as.Date("2026-12-31"))
px <- function(d) X0 + (as.numeric(d) - d0) / (d1 - d0) * (X1 - X0)
py <- function(b) Y1 - b / YMAX * (Y1 - Y0)
col2 <- c(k3 = KR, k10 = US)
path_of <- function(tg) { r <- rb[rb$tg == tg, ]
  sprintf("<path d='M%s' fill='none' stroke='%s' stroke-width='1.6' stroke-linejoin='round'/>",
          paste(sprintf("%.1f,%.1f", px(r$date), py(r$beta)), collapse = " L"), col2[tg]) }
full_of <- function(tg) { b <- rb$full[rb$tg == tg][1]; ln(X0, py(b), X1, py(b), col2[tg], 1.2, "6 4") }
yt <- seq(0, YMAX, by = 0.1); xt <- seq(2011, 2025, by = 2)
svg2 <- paste0(
  "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 1000 400' font-family=\"'Noto Serif KR','AppleMyungjo',serif\">",
  "<rect width='1000' height='400' fill='#ffffff'/>",
  paste0(sapply(yt, function(v) paste0(ln(X0, py(v), X1, py(v), if (v == 0) "#8a8984" else "#e4e3dd", 1),
                                         tx(X0 - 10, py(v) + 6, formatC(v, format = "f", digits = 1), 15, 400, MUTE, "end"))), collapse = ""),
  paste0(sapply(xt, function(y) { x <- px(as.Date(paste0(y, "-01-01")))
    paste0(ln(x, Y1, x, Y1 + 6, MUTE, 1), tx(x, Y1 + 28, y, 15, 400, MUTE)) }), collapse = ""),
  tx(X0, 30, "\u{C804}\u{C774} \u{ACC4}\u{C218}", 15, 400, MUTE, "start"),
  tx((X0 + X1) / 2, Y1 + 46, "\u{CC3D}\u{C758} \u{B05D} \u{B0A0}\u{C9DC}", 15, 400, MUTE),
  full_of("k3"), full_of("k10"), path_of("k3"), path_of("k10"),
  ln(500, 22, 536, 22, KR, 2.4), tx(544, 28, "3\u{B144}\u{BB3C} (\u{2190} \u{BBF8} 2\u{B144})", 16, 700, KR, "start"),
  ln(740, 22, 776, 22, US, 2.4), tx(784, 28, "10\u{B144}\u{BB3C} (\u{2190} \u{BBF8} 10\u{B144})", 16, 700, US, "start"),
  "</svg>")
FIG2_SVG <- "output/figures/paper_figure2_rolling.svg"
writeLines(svg2, FIG2_SVG, useBytes = TRUE)
F2 <- paste0("<figure class='fig'><figcaption>\u{ADF8}\u{B9BC} 2. 250\u{C77C} \u{B864}\u{B9C1} \u{C804}\u{C774} \u{ACC4}\u{C218}</figcaption>",
             "<img src='../figures/paper_figure2_rolling.svg'><p class='note'>",
             "\u{AC01} \u{B0A0}\u{C9DC}\u{C758} \u{AC12}\u{C740} \u{ADF8}\u{B0A0}\u{AE4C}\u{C9C0} 250\u{AC70}\u{B798}\u{C77C} \u{CC3D}\u{C5D0}\u{C11C} \u{0394}y(t+1)\u{B97C} s(t)\u{C5D0} \u{B2E8}\u{C21C} \u{D68C}\u{ADC0}\u{D55C} \u{ACC4}\u{C218}\u{B85C}, \u{C2DD} (1)\u{C758} \u{0394}y(t)\u{C640} \u{B354}\u{BBF8}\u{B97C} \u{B123}\u{C9C0} \u{C54A}\u{C544} \u{C218}\u{C900}\u{C774} \u{C2DD} (1)\u{C758} \u{03B2}\u{C640} \u{C870}\u{AE08} \u{B2E4}\u{B97C} \u{C218} \u{C788}\u{B2E4}. \u{C810}\u{C120}\u{C740} \u{C2DD} (1)\u{C758} \u{C804}\u{CCB4} \u{D45C}\u{BCF8} \u{03B2}(3\u{B144}\u{BB3C} 0.29, 10\u{B144}\u{BB3C} 0.30)\u{B2E4}.",
             src("res$rolling_beta (figure5_rolling_beta.png\u{C640} \u{AC19}\u{C740} \u{ACC4}\u{C5F4})"), "</p></figure>")

# ---- appendix tables A1-A5 ------------------------------------------------------------------
# A1 unit roots
ur <- res$unit_root
ur <- ur[ur$series %in% c("kr3y (level)", "kr10y (level)", "us2y (level)", "us10y (level)", "dy_kr3y", "dy_kr10y",
                        "s_us2y", "s_us10y", "abs_kr1y_gap", "fut3_cum", "vix"), ]   # main text + appendix B conditions (11-29 trim)
used_ko <- function(x, s) ifelse(grepl("(level)", s, fixed = TRUE), "\u{CC28}\u{BD84}", ifelse(x == "level", "\u{C218}\u{C900}", ifelse(x == "250-day rolling z", "250\u{C77C} z", "\u{ADF8}\u{B300}\u{B85C}")))
ser_ko <- c("kr3y (level)" = "\u{AD6D}\u{ACE0}\u{CC44} 3\u{B144} \u{AE08}\u{B9AC} (\u{C218}\u{C900})", "kr10y (level)" = "\u{AD6D}\u{ACE0}\u{CC44} 10\u{B144} \u{AE08}\u{B9AC} (\u{C218}\u{C900})",
            "us2y (level)" = "\u{BBF8}\u{AD6D} 2\u{B144} \u{AE08}\u{B9AC} (\u{C218}\u{C900})", "us10y (level)" = "\u{BBF8}\u{AD6D} 10\u{B144} \u{AE08}\u{B9AC} (\u{C218}\u{C900})",
            dy_kr3y = "\u{AD6D}\u{ACE0}\u{CC44} 3\u{B144} \u{C77C}\u{BCC4} \u{BCC0}\u{D654} \u{0394}y", dy_kr10y = "\u{AD6D}\u{ACE0}\u{CC44} 10\u{B144} \u{C77C}\u{BCC4} \u{BCC0}\u{D654} \u{0394}y",
            s_us2y = "\u{BBF8}\u{AD6D} 2\u{B144} \u{CDA9}\u{ACA9} s", s_us10y = "\u{BBF8}\u{AD6D} 10\u{B144} \u{CDA9}\u{ACA9} s", abs_kr1y_gap = "G: |\u{AD6D}\u{ACE0}\u{CC44} 1\u{B144} \u{2212} \u{AE30}\u{C900}\u{AE08}\u{B9AC}|",
            fut3_cum = "F: \u{C678}\u{AD6D}\u{C778} 3\u{B144} \u{C120}\u{BB3C} \u{B204}\u{C801} \u{C21C}\u{B9E4}\u{C218}", vix = "V: log VIX")
TA1 <- tbl(tr(c("\u{ACC4}\u{C5F4}", "N", "ADF \u{03C4}", "5% \u{C784}\u{ACC4}\u{AC12}", "KPSS", "KPSS p", "I(1) \u{D310}\u{C815}", "\u{BD84}\u{C11D}\u{C5D0} \u{C0AC}\u{C6A9}\u{D55C} \u{D615}\u{D0DC}"), "th"),
  sapply(seq_len(nrow(ur)), function(i) with(ur[i, ], tr(c(ser_ko[[series]], format(n, big.mark = ","), f(adf_tau, 2), f(adf_cv5, 2), f(kpss, 3),
    fp(kpss_p), ifelse(I1, "\u{C608}", "\u{C544}\u{B2C8}\u{C624}"), used_ko(used_as, series))))),
  "\u{D45C} A1. \u{B2E8}\u{C704}\u{ADFC} \u{AC80}\u{C815}",
  paste0("ADF\u{B294} \u{C0C1}\u{C218}\u{D56D}\u{ACFC} AIC \u{C2DC}\u{CC28}, KPSS\u{B294} \u{C218}\u{C900} \u{C815}\u{C0C1}\u{C131} \u{ADC0}\u{BB34}\u{AC00}\u{C124}. I(1) \u{D310}\u{C815} = ADF\u{AC00} \u{B2E8}\u{C704}\u{ADFC}\u{C744} \u{AE30}\u{AC01}\u{D558}\u{C9C0} \u{BABB}\u{D558}\u{ACE0} KPSS\u{AC00} \u{C815}\u{C0C1}\u{C131}\u{C744} \u{AE30}\u{AC01}\u{D55C} \u{ACBD}\u{C6B0}(\u{C0AC}\u{C804} \u{ADDC}\u{CE59}). ",
         "\u{AE08}\u{B9AC} \u{C218}\u{C900}\u{C740} I(1)\u{C774}\u{B77C} \u{BD84}\u{C11D}\u{C5D0}\u{B294} \u{CC28}\u{BD84}(\u{0394}y, s)\u{C744} \u{C0AC}\u{C6A9}\u{D55C}\u{B2E4}. \u{AD6D}\u{ACE0}\u{CC44} \u{BCC0}\u{D654}\u{C758} KPSS\u{B294} 5%\u{C5D0}\u{C11C} \u{ACBD}\u{ACC4}\u{C801}\u{C73C}\u{B85C} \u{AE30}\u{AC01}\u{D558}\u{C9C0}\u{B9CC} 1%\u{C5D0}\u{C11C}\u{B294} \u{AE30}\u{AC01}\u{D558}\u{C9C0} \u{BABB}\u{D55C}\u{B2E4}(3.1\u{C808}). \u{BD80}\u{B85D} B\u{C758} \u{C138} \u{C870}\u{AC74}(G, F, V)\u{C740} \u{C218}\u{C900} \u{ADF8}\u{B300}\u{B85C}\u{B2E4}. KPSS p\u{B294} \u{D45C} \u{BCF4}\u{AC04}\u{AC12}\u{C774}\u{B77C} 0.01\u{2013}0.10\u{C5D0}\u{C11C} \u{C798}\u{B9B0}\u{B2E4}.", src("appendixA_unit_root.csv")))
# A2 diagnostics
dg <- res$diagnostics
TA2 <- tbl(c(th_span(c("", "Ljung\u{2013}Box Q(10)", "ARCH LM(5)", "VIF (\u{C124}\u{C815} A \u{C2DD})"), c(1, 2, 2, 3)),
             tr(c("\u{BAA9}\u{D45C}", "Q", "p", "LM", "p", "|kr1y_gap|", "fut3", "log VIX"), "th")),
  sapply(seq_len(nrow(dg)), function(i) with(dg[i, ], tr(c(tg_ko[target], f(ljung_box_q10, 2), fp(lb_p), f(arch_lm5, 1), fp(arch_p),
    f(vif_H1, 2), f(vif_H2, 2), f(vif_H3, 2))))),
  "\u{CC38}\u{ACE0} \u{D45C} R1. \u{C794}\u{CC28} \u{C9C4}\u{B2E8} (\u{C124}\u{C815} A, \u{BCF8}\u{BB38} \u{C81C}\u{C678})",
  paste0("\u{C794}\u{CC28}\u{C5D0} \u{B0A8}\u{C740} \u{C790}\u{AE30}\u{C0C1}\u{AD00}\u{C740} \u{C5C6}\u{C9C0}\u{B9CC}(Ljung\u{2013}Box) \u{C870}\u{AC74}\u{BD80} \u{C774}\u{BD84}\u{C0B0}\u{C740} \u{AC15}\u{D558}\u{B2E4}(ARCH LM). \u{ADF8}\u{B798}\u{C11C} \u{D45C}\u{C900}\u{C624}\u{CC28}\u{B294} HAC\u{B85C} \u{AD6C}\u{D558}\u{ACE0} \u{BCC0}\u{B3D9}\u{C131}\u{C740} GARCH-X\u{B85C} \u{B530}\u{B85C} \u{BCF8}\u{B2E4}. ",
         "VIF\u{B294} \u{C138} \u{C870}\u{AC74} \u{C0AC}\u{C774}\u{C758} \u{ACF5}\u{C120}\u{C131} \u{C9C0}\u{D45C}\u{B2E4}.", src("diagnostics.csv")))
# A3 R2 decomposition (10-year, no trend, no mon)
rb2 <- res$robustness[grepl("^R2", res$robustness$check) & res$robustness$target == "k10", ]
r2g <- function(tp, term, col) pick_v(rb2[rb2$check == paste0("R2 split by tp_", tp) & rb2$term == term, col])
pick_v <- function(v) if (length(v)) v[1] else NA
terms_a3 <- c("s_exp", "s_tp", "s_exp:vix", "s_tp:vix", "s_exp:fut3_cum", "s_tp:fut3_cum", "s_exp:abs_kr1y_gap", "s_tp:abs_kr1y_gap")
lab_a3 <- c("s_exp (\u{AE30}\u{B300} \u{BD80}\u{BD84})", "s_tp (\u{AE30}\u{AC04} \u{D504}\u{B9AC}\u{BBF8}\u{C5C4} \u{BD80}\u{BD84})", "s_exp \u{00D7} log VIX", "s_tp \u{00D7} log VIX", "s_exp \u{00D7} fut3", "s_tp \u{00D7} fut3",
            "s_exp \u{00D7} |kr1y_gap|", "s_tp \u{00D7} |kr1y_gap|")
TA3 <- tbl(c(th_span(c("", "ACM \u{BD84}\u{D574}", "KW \u{BD84}\u{D574}"), c(1, 2, 2)), tr(c("\u{D56D} (10\u{B144}\u{BB3C})", "\u{ACC4}\u{C218}", "p", "\u{ACC4}\u{C218}", "p"), "th")),
  sapply(seq_along(terms_a3), function(i) tr(c(lab_a3[i], f(r2g("acm", terms_a3[i], "est")), fp(r2g("acm", terms_a3[i], "p")),
                                            f(r2g("kw", terms_a3[i], "est")), fp(r2g("kw", terms_a3[i], "p"))))),
  "\u{D45C} A2. \u{BBF8}\u{AD6D} 10\u{B144}\u{BB3C} \u{CDA9}\u{ACA9}\u{C758} \u{AE30}\u{B300}\u{00B7}\u{AE30}\u{AC04} \u{D504}\u{B9AC}\u{BBF8}\u{C5C4} \u{BD84}\u{D574} (\u{C0AC}\u{D6C4} \u{C810}\u{AC80}, 5.3\u{C808})",
  paste0("s_tp = \u{BBF8}\u{AD6D} 10\u{B144}\u{BB3C} \u{AE30}\u{AC04} \u{D504}\u{B9AC}\u{BBF8}\u{C5C4} \u{BCC0}\u{D654}(ACM: Adrian, Crump and Moench 2013; KW: Kim and Wright 2005), s_exp = s \u{2212} s_tp. ",
         "\u{C2DD} (4)\u{C5D0}\u{C11C} s\u{B97C} \u{B450} \u{BD80}\u{BD84}\u{C73C}\u{B85C} \u{B098}\u{B208} \u{AC83}(\u{CD94}\u{C138}\u{00B7}mon \u{C5C6}\u{C74C}). \u{BCF4}\u{C815} \u{C5C6}\u{C774} \u{BCF4}\u{ACE0}\u{D55C}\u{B2E4}.", src("table6_robustness.csv (R2 \u{D589})")))
# A4 out-of-sample, all comparisons
t5o <- res$table5
cmp_ko <- c("M1 vs M0" = "M1 vs M0 (\u{C0C1}\u{C218} \u{C608}\u{CE21})", "M2 vs M1" = "M2 vs M1", "M4 vs M1 (N5)" = "M4 vs M1 (N5)",
            "M4 vs M2 (N7, non-nested)" = "M4 vs M2 (N7, \u{BE44}\u{C911}\u{CCA9})", "M3 vs M1" = "M3 vs M1 (LASSO)", "M3 vs M2 (non-nested)" = "M3 vs M2 (\u{BE44}\u{C911}\u{CCA9})")
TA4 <- tbl(tr(c("\u{BAA9}\u{D45C}", "\u{BE44}\u{AD50}", "N", "R\u{00B2}_OOS", "Clark\u{2013}West p", "GW \u{BB34}\u{C870}\u{AC74}\u{BD80} p", "\u{C218}\u{C5C5} gwtest p"), "th"),
  sapply(seq_len(nrow(t5o)), function(i) with(t5o[i, ], tr(c(tg_short_ko[target], cmp_ko[comparison], format(n, big.mark = ","),
    paste0(f(100 * r2_oos, 2), "%"), fp(cw_p), fp(p_uncond), fp(gw_course_p))))),
  "\u{CC38}\u{ACE0} \u{D45C} R2. \u{D45C}\u{BCF8}\u{C678} \u{C608}\u{CE21} \u{BE44}\u{AD50} \u{C804}\u{CCB4} (2014-01-10 ~ 2026-10, 1,000\u{C77C} \u{B864}\u{B9C1}, \u{BCF8}\u{BB38} \u{C81C}\u{C678})",
  paste0("R\u{00B2}_OOS = 1 \u{2212} MSFE(\u{C55E} \u{BAA8}\u{D615})/MSFE(\u{B4A4} \u{BAA8}\u{D615}). Clark\u{2013}West\u{B294} \u{C911}\u{CCA9} \u{BE44}\u{AD50}\u{C5D0}\u{B9CC} \u{C4F0}\u{BA70} \u{B2E8}\u{CE21}\u{C774}\u{B2E4}. GW \u{BB34}\u{C870}\u{AC74}\u{BD80} p\u{B294} \u{C591}\u{CE21}(\u{BCF8}\u{BB38} N7\u{C740} \u{AC19}\u{C740} \u{D1B5}\u{ACC4}\u{B7C9}\u{C758} \u{B2E8}\u{CE21}). ",
         "M0 = \u{C0C1}\u{C218}, M3 = \u{B864}\u{B9C1} LASSO(BIC, 20\u{C77C}\u{B9C8}\u{B2E4} \u{C7AC}\u{CD94}\u{C815}; \u{D6C4}\u{BCF4} 8\u{AC1C} \u{C870}\u{AC74}\u{ACFC} \u{C0C1}\u{D638}\u{C791}\u{C6A9}). \u{C804}\u{CCB4} \u{D45C}\u{BCF8} LASSO\u{C640} Elastic Net\u{C740} \u{B450} \u{B9CC}\u{AE30} \u{BAA8}\u{B450} \u{C0C1}\u{D638}\u{C791}\u{C6A9} \u{D6C4}\u{BCF4} 8\u{AC1C} \u{C911} \u{D558}\u{B098}\u{B3C4} \u{ACE0}\u{B974}\u{C9C0} \u{C54A}\u{B294}\u{B2E4}(table4_lasso.csv). ",
         "\u{C218}\u{C5C5} gwtest p\u{B294} \u{C218}\u{C5C5} \u{CF54}\u{B4DC} gw.test(\u{03C4} = 1)\u{C758} \u{ACB0}\u{ACFC}\u{B85C}, \u{C808}\u{B300} \u{C624}\u{CC28} \u{C190}\u{C2E4}\u{C758} \u{BB34}\u{C870}\u{AC74}\u{BD80} \u{AC80}\u{C815}(\u{C591}\u{CE21})\u{C774}\u{B2E4}.", src("table5_oos.csv")))
# A5 Holm over all 14 tests
h14 <- res$part3$holm14
lab14 <- function(x) { mat <- ifelse(grepl(" k3$", x), " \u{00B7} 3\u{B144}\u{BB3C}", " \u{00B7} 10\u{B144}\u{BB3C}"); x <- sub(" k(3|10)$", "", x)
  h <- c(H1 = "P1 \u{AE30}\u{B300}", H2 = "P2 \u{C218}\u{AE09} (s\u{207A})", H3 = "P3 \u{C704}\u{D5D8}")
  ifelse(grepl("^P1 spec A ", x), paste0("1\u{BD80} \u{C124}\u{C815} A ", h[sub("^P1 spec A ", "", x)]), paste0("3\u{BD80} ", test_ko[substr(x, 1, 2)])) |> paste0(mat) }
TA5 <- tbl(tr(c("\u{AC80}\u{C815}", "p", "14\u{AC1C} Holm p"), "th"),
  sapply(seq_len(nrow(h14)), function(i) with(h14[i, ], tr(c(lab14(test), fp(p), bold_if(fp(p_holm_14), p_holm_14 < 0.05))))),
  "\u{CC38}\u{ACE0} \u{D45C} R3. 1\u{BD80}(\u{C124}\u{C815} A) 6\u{AC1C}\u{C640} 3\u{BD80} 8\u{AC1C}\u{B97C} \u{D569}\u{CE5C} 14\u{AC1C} Holm \u{BCF4}\u{C815} (\u{BCF8}\u{BB38} \u{C81C}\u{C678})",
  paste0("\u{BCF8}\u{BB38} \u{D310}\u{C815}\u{C740} \u{BB36}\u{C74C}\u{BCC4}(1\u{BD80} 6\u{AC1C}, 3\u{BD80} 8\u{AC1C}) \u{BCF4}\u{C815}\u{C744} \u{B530}\u{B978}\u{B2E4}. \u{C774} \u{D45C}\u{B294} \u{B450} \u{BB36}\u{C74C}\u{C744} \u{D569}\u{CCD0}\u{B3C4} \u{ACB0}\u{B860}\u{C774} \u{AC19}\u{C740}\u{C9C0} \u{BCF4}\u{C774}\u{B294} \u{AC01}\u{C8FC}\u{C6A9}\u{C774}\u{B2E4}. \u{AD75}\u{AC8C} = 14\u{AC1C} Holm p < 0.05.",
         src("table8c_holm14_footnote.csv")))

# A6 exogeneity (Granger) check
gr <- res$granger
TA6 <- tbl(c(th_span(c("", "", "\u{BBF8}\u{AD6D} \u{C2DD}: s(t) \u{2190} \u{AD6D}\u{ACE0}\u{CC44} \u{C2DC}\u{CC28}", "\u{C2DD} (1)\u{C758} \u{03B2}"), c(1, 2, 4, 2)),
             tr(c("\u{BAA9}\u{D45C}", "\u{C2DC}\u{CC28} p", "N", "\u{AD6D}\u{ACE0}\u{CC44} \u{C2DC}\u{CC28} \u{ACC4}\u{C218} \u{D569}", "Wald \u{03C7}\u{00B2}(p)", "p", "\u{0394}R\u{00B2} (%p)", "\u{AE30}\u{C900}", "+ \u{AD6D}\u{ACE0}\u{CC44} \u{C2DC}\u{CC28}"), "th")),
  sapply(seq_len(nrow(gr)), function(i) with(gr[i, ], tr(c(tg_ko[target], lags, format(n, big.mark = ","), f(sum_kr), f(W, 2),
    bold_if(fp(p), p < 0.05), f(100 * dR2, 2), f(beta0_base), f(beta0_with_lags))))),
  "\u{D45C} A3. \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9}\u{C758} \u{C678}\u{C0DD}\u{C131} \u{C810}\u{AC80} (Granger \u{AC80}\u{C815})",
  paste0("s(t)\u{B97C} \u{C790}\u{AE30} \u{C2DC}\u{CC28} p\u{AC1C}\u{C640} \u{AD6D}\u{ACE0}\u{CC44} \u{BCC0}\u{D654} \u{0394}y(t\u{2212}1), \u{2026}, \u{0394}y(t\u{2212}p)\u{C5D0} \u{D68C}\u{ADC0}\u{D558}\u{ACE0} \u{AD6D}\u{ACE0}\u{CC44} \u{C2DC}\u{CC28} \u{ACC4}\u{C218}\u{AC00} \u{BAA8}\u{B450} 0\u{C778}\u{C9C0} HAC Wald\u{B85C} \u{AC80}\u{C815}\u{D55C}\u{B2E4}. ",
         "\u{0394}y(t)\u{B294} s(t)\u{C640} \u{C2DC}\u{AC04}\u{C774} \u{ACB9}\u{CCD0} \u{B123}\u{C9C0} \u{C54A}\u{B294}\u{B2E4}. \u{0394}R\u{00B2}\u{B294} \u{AD6D}\u{ACE0}\u{CC44} \u{C2DC}\u{CC28}\u{B97C} \u{B354}\u{D588}\u{C744} \u{B54C} \u{B298}\u{C5B4}\u{B09C} R\u{00B2}. \u{C624}\u{B978}\u{CABD} \u{B450} \u{C5F4}\u{C740} \u{AC19}\u{C740} \u{C2DC}\u{CC28}\u{B97C} \u{C2DD} (1)\u{C5D0} \u{B123}\u{AE30} \u{C804}\u{ACFC} \u{D6C4}\u{C758} \u{03B2}. \u{AD75}\u{AC8C} = p < 0.05.",
         src("granger_exogeneity.csv")))

# ---- part 4 (design v7): GARCH-X and volatility forecasts, VaR, multi-horizon pass-through and FEVD ----
P4 <- res$part4
stopifnot(!is.null(P4))
gxv <- function(tg, model, term, col = "est") { r <- P4$garchx[P4$garchx$target == tg & P4$garchx$model == model & P4$garchx$term == term, col]; if (length(r)) r else NA }
cf_se <- function(tg, model, term) paste0(f(gxv(tg, model, term), 3), "<br><span class='se'>(", f(gxv(tg, model, term, "se"), 3), ")</span>")
row7 <- function(lab, model, term) tr(c(lab, cf_se("k3", model, term), "", "", "", cf_se("k10", model, term), "", "", ""))
tst <- P4$tests; vc <- P4$vol_compare
test_row <- function(code, lab, eff_fmt) {
  cells <- lab
  for (tg in names(tg_ko)) { r <- tst[startsWith(tst$test, code) & tst$target == tg, ]
    cells <- c(cells, eff_fmt(r$effect_value), f(ifelse(abs(r$stat) < 0.005, 0, r$stat), 2), fp(r$p), bold_if(fp(r$p_holm), r$p_holm < 0.05)) }
  tr(cells) }
pctf <- function(x) paste0(f(100 * x, 2), "%")
T7 <- tbl(c(th_span(c("", "3\u{B144}\u{BB3C}", "10\u{B144}\u{BB3C}"), c(1, 4, 4)),
            tr(c("(a) \u{BBF8}\u{B9AC} \u{C815}\u{D55C} \u{AC80}\u{C815} (Holm 8\u{AC1C})", "\u{D6A8}\u{ACFC}", "\u{D1B5}\u{ACC4}\u{B7C9}", "p", "Holm p", "\u{D6A8}\u{ACFC}", "\u{D1B5}\u{ACC4}\u{B7C9}", "p", "Holm p"), "th")),
  c(test_row("V1", "V1 d(log VIX) > 0 (LR, \u{03C7}\u{0304}\u{00B2})", function(x) f(x, 3)),
    test_row("V2", "V2 c_hi = c_lo (LR, \u{C591}\u{CE21})", function(x) f(x, 3)),
    test_row("V3", "V3 G1 vs G0: \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9} (QLIKE, DMW)", pctf),
    test_row("V4", "V4 G2 vs G1: + log VIX (QLIKE, DMW)", pctf),
    tr(c("<b>(b) GARCH-X \u{CD94}\u{C815} (Student t)</b>", rep("", 8)), cls = "sec")),
  "\u{D45C} 7. \u{BCC0}\u{B3D9}\u{C131} \u{C804}\u{C774}: GARCH-X\u{C640} \u{BCC0}\u{B3D9}\u{C131} \u{C608}\u{CE21} (\u{C124}\u{ACC4} v7)",
  paste0("\u{BD84}\u{C0B0}\u{C2DD} h(t+1) = \u{03C9} + \u{03B1} \u{03B5}(t)\u{00B2} + \u{03B2} h(t) + c\u{00B7}s(t)\u{00B2}/100 + d\u{00B7}log VIX(t). V1\u{C740} d = 0\u{C744} c\u{B9CC} \u{C788}\u{B294} GARCH-X\u{C640} \u{BE44}\u{AD50}\u{D558}\u{B294} \u{C6B0}\u{B3C4}\u{BE44} \u{AC80}\u{C815}\u{C774}\u{BA70} d \u{2265} 0 \u{C81C}\u{C57D} \u{B54C}\u{BB38}\u{C5D0} \u{03C7}\u{0304}\u{00B2}(50:50)\u{B97C} \u{C4F4}\u{B2E4}. ",
         "V2\u{B294} c\u{B97C} VIX\u{AC00} \u{C911}\u{C559}\u{AC12}\u{BCF4}\u{B2E4} \u{B192}\u{C740} \u{B0A0}(c_hi)\u{ACFC} \u{B0AE}\u{C740} \u{B0A0}(c_lo)\u{B85C} \u{B098}\u{B208}\u{B2E4}(\u{D3C9}\u{ADE0}\u{C2DD}\u{C5D0} HV, s \u{00D7} HV \u{D3EC}\u{D568}). \u{D6A8}\u{ACFC} = c_hi \u{2212} c_lo. ",
         "V3\u{00B7}V4\u{B294} 1,000\u{C77C} \u{B864}\u{B9C1} \u{CC3D}(20\u{C77C}\u{B9C8}\u{B2E4} \u{C7AC}\u{CD94}\u{C815})\u{C758} 1\u{C77C} \u{C55E} \u{BD84}\u{C0B0} \u{C608}\u{CE21} 3,140\u{AC1C}\u{B97C} M1 \u{C608}\u{CE21}\u{C624}\u{CC28} \u{C81C}\u{ACF1}(\u{D558}\u{D55C} 0.01)\u{C5D0} \u{B300}\u{D574} QLIKE\u{B85C} \u{BE44}\u{AD50}\u{D55C} DMW \u{B2E8}\u{CE21} \u{AC80}\u{C815}\u{C774}\u{B2E4}. \u{D6A8}\u{ACFC} = \u{C0C1}\u{B300} QLIKE \u{AC1C}\u{C120}(\u{C591}\u{C218} = \u{D070} \u{BAA8}\u{D615}\u{C774} \u{B098}\u{C74C}). ",
         "\u{C124}\u{ACC4}\u{B294} \u{ACB0}\u{ACFC} \u{C804}\u{C5D0} \u{CEE4}\u{BC0B}\u{D588}\u{B2E4}(docs/\u{C870}\u{AC74}\u{BCC4}\u{C804}\u{C774}_4\u{BD80}_\u{BCC0}\u{B3D9}\u{C131}\u{C124}\u{ACC4}.md). \u{AD75}\u{AC8C} = Holm p < 0.05."))
# GARCH-X coefficient panel appended as extra rows
T7 <- sub("</table>", paste0(
  row7("\u{03B1} (ARCH)", "V1: c + d logVIX", "alpha1"), row7("\u{03B2} (GARCH)", "V1: c + d logVIX", "beta1"),
  row7("c (\u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9}\u{00B2} / 100)", "V1: c + d logVIX", "vxreg1"), row7("d (log VIX)", "V1: c + d logVIX", "vxreg2"),
  "</table>"), T7, fixed = TRUE)
T7 <- gsub("<tr class='sec'><td><b>\\(b\\)[^<]*</b></td>(<td></td>){8}</tr>",
           "<tr class='sec'><td colspan='9'><b>(b) V1 \u{BAA8}\u{D615}\u{C758} \u{BD84}\u{C0B0}\u{C2DD} \u{ACC4}\u{C218} (\u{AD04}\u{D638}: robust \u{D45C}\u{C900}\u{C624}\u{CC28})</b></td></tr>", T7)

vr <- P4$var
var_row <- function(m) { cells <- m
  for (tg in names(tg_ko)) for (q in c(0.01, 0.05)) { r <- vr[vr$target == tg & vr$level == q & vr$model == m, ]
    cells <- c(cells, paste0(f(100 * r$rate, 2), "%"), fp(r$kupiec_p)) }
  tr(cells) }
model_ko <- c(RiskMetrics = "RiskMetrics (\u{03BB} = 0.94)", G0 = "G0 GARCH-t", G1 = "G1 + \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9}", G2 = "G2 + \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9} + log VIX")
T8 <- tbl(c(th_span(c("", "3\u{B144}\u{BB3C}", "10\u{B144}\u{BB3C}"), c(1, 4, 4)),
            th_span(c("", "1% VaR", "5% VaR", "1% VaR", "5% VaR"), c(1, 2, 2, 2, 2)),
            tr(c("\u{BAA8}\u{D615}", "\u{C704}\u{BC18}\u{C728}", "Kupiec p", "\u{C704}\u{BC18}\u{C728}", "Kupiec p", "\u{C704}\u{BC18}\u{C728}", "Kupiec p", "\u{C704}\u{BC18}\u{C728}", "Kupiec p"), "th")),
  sapply(names(model_ko), function(m) sub(paste0("<td>", m, "</td>"), paste0("<td>", model_ko[m], "</td>"), var_row(m), fixed = TRUE)),
  "\u{D45C} 8. \u{AD6D}\u{ACE0}\u{CC44} \u{AE08}\u{B9AC} \u{C0C1}\u{C2B9} \u{C704}\u{D5D8}\u{C758} 1\u{C77C} VaR (\u{C11C}\u{C220}\u{C801} \u{BD84}\u{C11D})",
  paste0("\u{AD6D}\u{ACE0}\u{CC44} \u{AE08}\u{B9AC} \u{C0C1}\u{C2B9}(\u{CC44}\u{AD8C} \u{AC00}\u{ACA9} \u{D558}\u{B77D})\u{C744} \u{C190}\u{C2E4}\u{B85C} \u{BCF8} \u{C704}\u{CABD} \u{AF2C}\u{B9AC} VaR. \u{D45C} 7\u{ACFC} \u{AC19}\u{C740} \u{B864}\u{B9C1} \u{C608}\u{CE21} 3,140\u{C77C}. \u{C704}\u{BC18}\u{C728}\u{C758} \u{AE30}\u{B300}\u{AC12}\u{C740} 1%\u{C640} 5%\u{C774}\u{ACE0}, Kupiec \u{AC80}\u{C815}\u{C740} \u{C704}\u{BC18}\u{C728}\u{C774} \u{AE30}\u{B300}\u{AC12}\u{ACFC} \u{AC19}\u{C740}\u{C9C0}\u{B97C} \u{BCF8}\u{B2E4}(p\u{AC00} \u{C791}\u{C73C}\u{BA74} VaR\u{AC00} \u{D2C0}\u{B9BC}). ",
         "RiskMetrics\u{B294} M1 \u{C608}\u{CE21}\u{C624}\u{CC28}\u{C758} EWMA \u{BD84}\u{C0B0}\u{ACFC} \u{C815}\u{ADDC} \u{BD84}\u{C704}\u{C218}, G \u{BAA8}\u{D615}\u{C740} Student t \u{BD84}\u{C704}\u{C218}\u{B97C} \u{C4F4}\u{B2E4}. \u{BCF4}\u{C815} \u{C5C6}\u{B294} \u{C11C}\u{C220}\u{C801} \u{BD84}\u{C11D}\u{C774}\u{B2E4}."))

# figure 3: (a) direct multi-horizon beta_h for the 10y pair by shock type, (b) rolling FEVD US share
mh <- P4$multi_horizon[P4$multi_horizon$target == "k10", ]
rf <- P4$var_model$rolling_fevd
W3 <- 1000; H3 <- 380
ax_a <- list(x0 = 70, x1 = 470, y0 = 50, y1 = 320, ymax = 0.6)
ax_b <- list(x0 = 560, x1 = 975, y0 = 50, y1 = 320, ymax = 0.3)
pxa <- function(h) ax_a$x0 + (h - 1) / 9 * (ax_a$x1 - ax_a$x0); pya <- function(b) ax_a$y1 - b / ax_a$ymax * (ax_a$y1 - ax_a$y0)
rd0 <- as.numeric(as.Date("2014-01-01")); rd1 <- as.numeric(as.Date("2027-01-01"))
pxb <- function(d) ax_b$x0 + (as.numeric(d) - rd0) / (rd1 - rd0) * (ax_b$x1 - ax_b$x0); pyb <- function(v) ax_b$y1 - v / ax_b$ymax * (ax_b$y1 - ax_b$y0)
pline <- function(x, y, col, w = 2, dash = NULL) sprintf("<path d='M%s' fill='none' stroke='%s' stroke-width='%g'%s stroke-linejoin='round'/>",
  paste(sprintf("%.1f,%.1f", x, y), collapse = " L"), col, w, if (is.null(dash)) "" else paste0(" stroke-dasharray='", dash, "'"))
GRY <- "#8a8984"
svg3 <- paste0(
  "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 ", W3, " ", H3, "' font-family=\"'Noto Serif KR','AppleMyungjo',serif\">",
  "<rect width='", W3, "' height='", H3, "' fill='#ffffff'/>",
  paste0(sapply(seq(0, ax_a$ymax, 0.1), function(v) paste0(ln(ax_a$x0, pya(v), ax_a$x1, pya(v), if (v == 0) GRY else "#e4e3dd", 1),
    tx(ax_a$x0 - 8, pya(v) + 5, formatC(v, format = "f", digits = 1), 15, 400, MUTE, "end"))), collapse = ""),
  paste0(sapply(1:10, function(h) tx(pxa(h), ax_a$y1 + 24, h, 15, 400, MUTE)), collapse = ""),
  tx((ax_a$x0 + ax_a$x1) / 2, ax_a$y1 + 46, "h (\u{D55C}\u{AD6D} \u{AC70}\u{B798}\u{C77C})", 15, 400, MUTE),
  tx(ax_a$x0, 24, "(a) 10\u{B144}\u{BB3C}: h\u{C77C} \u{B204}\u{C801} \u{C804}\u{C774} \u{03B2}_h", 17, 700, INK, "start"),
  pline(pxa(mh$h), pya(mh$beta_monetary), US, 2.4), pline(pxa(mh$h), pya(mh$beta_growth), KR, 2.4), pline(pxa(mh$h), pya(mh$beta), GRY, 1.6, "5 4"),
  tx(pxa(10) - 4, pya(mh$beta_monetary[10]) - 10, "\u{D1B5}\u{D654}\u{C815}\u{CC45}\u{D615}", 15, 700, US, "end"),
  tx(pxa(10) - 4, pya(mh$beta_growth[10]) + 22, "\u{C131}\u{C7A5}\u{D615}", 15, 700, KR, "end"),
  tx(pxa(1) + 4, pya(mh$beta[1]) + 24, "\u{C804}\u{CCB4}", 15, 400, GRY, "start"),
  paste0(sapply(seq(0, ax_b$ymax, 0.1), function(v) paste0(ln(ax_b$x0, pyb(v), ax_b$x1, pyb(v), if (v == 0) GRY else "#e4e3dd", 1),
    tx(ax_b$x0 - 8, pyb(v) + 5, paste0(round(100 * v), "%"), 15, 400, MUTE, "end"))), collapse = ""),
  paste0(sapply(seq(2014, 2026, 4), function(y) { x <- pxb(as.Date(paste0(y, "-01-01"))); paste0(ln(x, ax_b$y1, x, ax_b$y1 + 5, MUTE, 1), tx(x, ax_b$y1 + 24, y, 15, 400, MUTE)) }), collapse = ""),
  tx((ax_b$x0 + ax_b$x1) / 2, ax_b$y1 + 46, "\u{CC3D}\u{C758} \u{B05D} \u{B0A0}\u{C9DC}", 15, 400, MUTE),
  tx(ax_b$x0, 24, "(b) \u{AD6D}\u{ACE0}\u{CC44} \u{C608}\u{CE21}\u{C624}\u{CC28} \u{BD84}\u{C0B0} \u{C911} \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9} \u{BE44}\u{C728}", 17, 700, INK, "start"),
  pline(pxb(rf$end_date), pyb(rf$us_share_kr3), KR, 1.8), pline(pxb(rf$end_date), pyb(rf$us_share_kr10), US, 1.8),
  ln(ax_b$x0 + 10, ax_b$y0 + 6, ax_b$x0 + 40, ax_b$y0 + 6, KR, 2.4), tx(ax_b$x0 + 46, ax_b$y0 + 11, "3\u{B144}\u{BB3C}", 15, 700, KR, "start"),
  ln(ax_b$x0 + 110, ax_b$y0 + 6, ax_b$x0 + 140, ax_b$y0 + 6, US, 2.4), tx(ax_b$x0 + 146, ax_b$y0 + 11, "10\u{B144}\u{BB3C}", 15, 700, US, "start"),
  "</svg>")
# (old figure 3 of design v7 is no longer written to disk; the paper figure 3 is paper_figure3_us_share.svg)
F3 <- paste0("<figure class='fig'><figcaption>\u{ADF8}\u{B9BC} 3. \u{C804}\u{C774}\u{B294} \u{BA70}\u{CE60} \u{C720}\u{C9C0}\u{B418}\u{B294}\u{AC00}, \u{C2DC}\u{AE30}\u{C5D0} \u{B530}\u{B77C} \u{C5BC}\u{B9C8}\u{C778}\u{AC00}</figcaption>",
             "<img src='../figures/paper_figure3_horizon_fevd.svg'><p class='note'>",
             "(a) y(t+h) \u{2212} y(t)\u{B97C} s(t)\u{C5D0} \u{D68C}\u{ADC0}\u{D55C} \u{C9C1}\u{C811} \u{B2E4}\u{B2E8}\u{ACC4} \u{ACC4}\u{C218}(HAC \u{C2DC}\u{CC28} max(9, h)). \u{D1B5}\u{D654}\u{C815}\u{CC45}\u{D615}\u{00B7}\u{C131}\u{C7A5}\u{D615}\u{C740} s \u{00D7} mon\u{C744} \u{B123}\u{C740} \u{AC19}\u{C740} \u{C2DD}. ",
             "(b) 4\u{BCC0}\u{C218} VAR[\u{BBF8} 2\u{B144}, \u{BBF8} 10\u{B144}, \u{AD6D}\u{ACE0} 3\u{B144}, \u{AD6D}\u{ACE0} 10\u{B144}](\u{C2DC}\u{CC28} ", P4$var_model$lag_bic, ", BIC)\u{C744} 1,000\u{C77C} \u{CC3D}\u{C73C}\u{B85C} 20\u{C77C}\u{B9C8}\u{B2E4} \u{CD94}\u{C815}\u{D574} \u{AD6C}\u{D55C} 10\u{C77C} \u{C608}\u{CE21}\u{C624}\u{CC28} \u{BD84}\u{C0B0}\u{BD84}\u{D574}\u{C5D0}\u{C11C} \u{BBF8}\u{AD6D} \u{B450} \u{CDA9}\u{ACA9}\u{C758} \u{BE44}\u{C728}. Cholesky \u{C21C}\u{C11C}\u{B294} \u{C2DC}\u{AC04} \u{C21C}\u{C11C}(\u{BBF8}\u{AD6D} \u{2192} \u{D55C}\u{AD6D})\u{B2E4}.",
             src("res$part4$multi_horizon, res$part4$var_model$rolling_fevd"), "</p></figure>")

# appendix A7: supplementary GARCH-X checks, diagnostics, VAR Granger, cointegration
sp <- P4$supp; dg <- P4$diag; co <- P4$coint; gv <- P4$var_model$granger
chk_ko4 <- c("US up vs down shock: c+ = c-" = "\u{BBF8} \u{AE08}\u{B9AC} \u{C0C1}\u{C2B9} vs \u{D558}\u{B77D} \u{CDA9}\u{ACA9}: c\u{207A} = c\u{207B}",
             "P1 split: c(G high) = c(G low)" = "P1 \u{BD84}\u{D560}: c(G \u{B192}\u{C74C}) = c(G \u{B0AE}\u{C74C})",
             "P2 split: c+(F high) = c+(F low)" = "P2 \u{BD84}\u{D560}: c\u{207A}(F \u{B192}\u{C74C}) = c\u{207A}(F \u{B0AE}\u{C74C})",
             "V1 under gjrGARCH: d > 0 (chi-bar)" = "V1\u{C744} gjrGARCH\u{B85C}: d > 0 (\u{03C7}\u{0304}\u{00B2})")
TA7 <- tbl(c(th_span(c("", "3\u{B144}\u{BB3C}", "10\u{B144}\u{BB3C}"), c(1, 3, 3)), tr(c("\u{BCF4}\u{C870} \u{C810}\u{AC80} (\u{BCF4}\u{C815} \u{C5C6}\u{C74C})", "a", "b", "p", "a", "b", "p"), "th")),
  c(sapply(names(chk_ko4), function(k) { cells <- chk_ko4[k]
      for (tg in names(tg_ko)) { r <- sp[sp$check == k & sp$target == tg, ]; cells <- c(cells, f(r$a, 3), f(r$b, 3), bold_if(fp(r$p), r$p < 0.05)) }
      tr(cells) }),
    tr(c("\u{D45C}\u{C900}\u{D654} \u{C794}\u{CC28} Ljung\u{2013}Box(10) p: z / z\u{00B2} (V1 \u{BAA8}\u{D615})", "", fp(dg$lb_z[dg$target == "k3" & dg$model == "V1"]), fp(dg$lb_z2[dg$target == "k3" & dg$model == "V1"]),
         "", fp(dg$lb_z[dg$target == "k10" & dg$model == "V1"]), fp(dg$lb_z2[dg$target == "k10" & dg$model == "V1"])), cls = "sec"),
    tr(c("\u{ACF5}\u{C801}\u{BD84}: Phillips\u{2013}Ouliaris Pz (5% \u{C784}\u{ACC4}\u{AC12})", f(co$po_stat[2], 2), f(co$po_cv5[2], 2), ifelse(co$po_reject[2], "\u{AE30}\u{AC01}", "\u{C720}\u{C9C0}"),
         f(co$po_stat[1], 2), f(co$po_cv5[1], 2), ifelse(co$po_reject[1], "\u{AE30}\u{AC01}", "\u{C720}\u{C9C0}"))),
    tr(c("\u{ACF5}\u{C801}\u{BD84}: Johansen trace r = 0 (5% \u{C784}\u{ACC4}\u{AC12})", f(co$jo_r0[2], 2), f(co$jo_r0_cv5[2], 2), ifelse(co$jo_reject_r0[2], "\u{AE30}\u{AC01}", "\u{C720}\u{C9C0}"),
         f(co$jo_r0[1], 2), f(co$jo_r0_cv5[1], 2), ifelse(co$jo_reject_r0[1], "\u{AE30}\u{AC01}", "\u{C720}\u{C9C0}"))),
    paste0("<tr class='sec'><td colspan='7'>VAR Granger (\u{B450} \u{B9CC}\u{AE30} \u{D568}\u{AED8}): \u{BBF8}\u{AD6D} \u{2192} \u{AD6D}\u{ACE0}\u{CC44} F ", f(gv$F[gv$cause == "US -> KTB"], 2), ", p ", fp(gv$p[gv$cause == "US -> KTB"]),
           " \u{00B7} \u{AD6D}\u{ACE0}\u{CC44} \u{2192} \u{BBF8}\u{AD6D} F ", f(gv$F[gv$cause == "KTB -> US"], 2), ", p ", ifelse(gv$p[gv$cause == "KTB -> US"] < 1e-10, "< 1e-10", fp(gv$p[gv$cause == "KTB -> US"])), "</td></tr>")),
  "\u{D45C} A4. 4\u{BD80} \u{BCF4}\u{C870} \u{C810}\u{AC80}: GARCH-X \u{BCC0}\u{D615}, \u{C9C4}\u{B2E8}, \u{ACF5}\u{C801}\u{BD84}, VAR",
  paste0("a, b: \u{C0C1}\u{C2B9}\u{00B7}\u{D558}\u{B77D} \u{D589}\u{C740} c\u{207A}, c\u{207B}; \u{BD84}\u{D560} \u{D589}\u{C740} \u{C870}\u{AC74}\u{C774} \u{B192}\u{C740} \u{B0A0}\u{ACFC} \u{B0AE}\u{C740} \u{B0A0}\u{C758} c; gjrGARCH \u{D589}\u{C740} d\u{C640} \u{BE44}\u{B300}\u{CE6D} \u{ACC4}\u{C218} \u{03B3}. \u{ACF5}\u{C801}\u{BD84} \u{D589}\u{C758} a = \u{D1B5}\u{ACC4}\u{B7C9}, b = 5% \u{C784}\u{ACC4}\u{AC12}, p \u{C5F4} = \u{ADC0}\u{BB34}\u{AC00}\u{C124}(\u{ACF5}\u{C801}\u{BD84} \u{C5C6}\u{C74C})\u{C758} \u{AE30}\u{AC01} \u{C5EC}\u{BD80}. ",
         "\u{ACF5}\u{C801}\u{BD84} \u{C9DD}\u{C740} \u{AD6D}\u{ACE0} 3\u{B144}\u{2013}\u{BBF8} 2\u{B144}, \u{AD6D}\u{ACE0} 10\u{B144}\u{2013}\u{BBF8} 10\u{B144} \u{C218}\u{C900}(\u{D55C}\u{AD6D} t\u{C77C} \u{C885}\u{AC00}, \u{ADF8} \u{C804} \u{B9C8}\u{C9C0}\u{B9C9} \u{BBF8}\u{AD6D} \u{C885}\u{AC00}). ",
         "VAR Granger\u{C758} \u{AD6D}\u{ACE0}\u{CC44} \u{2192} \u{BBF8}\u{AD6D} \u{BC29}\u{D5A5}\u{C740} \u{D55C} \u{D589}\u{C758} \u{AD6D}\u{ACE0}\u{CC44} \u{C2DC}\u{CC28} \u{0394}y(t)\u{AC00} s(t)\u{C758} \u{C55E}\u{BD80}\u{BD84}\u{ACFC} \u{C2DC}\u{AC04}\u{C774} \u{ACB9}\u{CE58}\u{B294} \u{AE30}\u{ACC4}\u{C801} \u{AD00}\u{ACC4}\u{B97C} \u{D3EC}\u{D568}\u{D55C}\u{B2E4}(3.2\u{C808}, \u{D45C} A3\u{C740} \u{C774}\u{B97C} \u{BE7C}\u{ACE0} \u{AC80}\u{C815})."))

# ---- design v8: paper table 3 (US dependence and its decomposition), figure 3 (rolling FEVD, yearly decomposition) ------------------------------
P5 <- res$part5
stopifnot(!is.null(P5))
ps <- P5$period_stats; t5x <- P5$tests; vf <- P5$var_fevd
per_row <- function(tg, k) { r <- ps[ps$target == tg, ][k, ]; v <- vf[vf$response == sub("k", "kr", tg), ]
  tr(c(if (k == 1) tg_short_ko[tg] else "", c("2010\u{2013}19", "2020\u{2013}26")[k], format(r$n, big.mark = ","), f(r$beta, 3), f(sqrt(r$var_s), 2), f(sqrt(r$var_e), 2),
       paste0(f(100 * r$vr, 1), "%"), f(log(r$vr / (1 - r$vr)), 2), paste0(f(100 * c(v$share_early, v$share_late)[k], 1), "%"),
       paste0(f(100 * gvr(tg, k), 1), "%"))) }
# GARCH measure of the share: period mean of the daily conditional variance ratio (computed after the v8 run, see design v9 section 2)
gvr <- function(tg, k) { cv <- P5$cond_vr[P5$cond_vr$target == tg, ]; late <- cv$date >= as.Date("2020-01-01")
  mean(cv$vr[if (k == 1) !late else late]) }
fpb <- function(p) ifelse(is.na(p), "\u{2013}", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))
ci_txt <- function(lo, hi, pct = FALSE) if (pct) paste0("[", f(100 * lo, 1), ", ", f(100 * hi, 1), "]") else paste0("[", f(lo, 2), ", ", f(hi, 2), "]")
l_row <- function(code, lab) { cells <- lab
  for (tg in c("k3", "k10")) { r <- t5x[startsWith(t5x$test, code) & t5x$target == tg, ]; pc <- code == "L1"
    cells <- c(cells, if (pc) paste0("+", f(100 * r$estimate, 1), "%p") else f(r$estimate, 2), ci_txt(r$lo, r$hi, pc),
               fpb(r$p), if (is.na(r$p_holm)) "\u{2013}" else bold_if(fpb(r$p_holm), r$p_holm < 0.05)) }
  tr(c(cells, "")) }
TD <- tbl(c(tr(c("(a) \u{AE30}\u{AC04}\u{BCC4} \u{CD94}\u{C815}", "\u{AE30}\u{AC04}", "N", "\u{03B2}", "\u{03C3}_s (bp)", "\u{03C3}_e (bp)", "\u{BD84}\u{C0B0} \u{BE44}\u{C728}", "\u{B85C}\u{C9D3}", "\u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4}(VAR)", "\u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4}(GARCH)"), "th")),
  c(per_row("k3", 1), per_row("k3", 2), per_row("k10", 1), per_row("k10", 2),
    tr(c("<b>(b) \u{BD84}\u{D574}\u{C640} \u{AC80}\u{C815}</b>", "3\u{B144}\u{BB3C} \u{AC12}", "95% \u{AD6C}\u{AC04}", "p", "Holm p", "10\u{B144}\u{BB3C} \u{AC12}", "95% \u{AD6C}\u{AC04}", "p", "Holm p", ""), cls = "sec"),
    l_row("L1", "L1 \u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4} \u{C99D}\u{AC00} (\u{D655}\u{C778})"), l_row("L2", "L2 \u{CDA9}\u{ACA9} \u{D655}\u{B300} C_s"), l_row("L3", "L3 \u{C804}\u{C774} \u{AC15}\u{D654} C_\u{03B2}"),
    l_row("L4", "L4 \u{D55C}\u{AD6D} \u{ACE0}\u{C720} \u{BCC0}\u{B3D9} C_e"), l_row("L5", "L5 C_s \u{2212} C_\u{03B2}")),
  "\u{D45C} 3. \u{B192}\u{C544}\u{C9C4} \u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4}: \u{C138} \u{AC00}\u{C9C0} \u{CE21}\u{C815}\u{ACFC} \u{BD84}\u{D574}",
  paste0("(a) \u{C2DD} (1)\u{C744} \u{AE30}\u{AC04}\u{B9C8}\u{B2E4} \u{CD94}\u{C815}. \u{03C3}_s = \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9} \u{D45C}\u{C900}\u{D3B8}\u{CC28}, \u{03C3}_e = \u{C794}\u{CC28} \u{D45C}\u{C900}\u{D3B8}\u{CC28}, \u{BD84}\u{C0B0} \u{BE44}\u{C728} = \u{03B2}\u{00B2}\u{03C3}\u{00B2}_s / (\u{03B2}\u{00B2}\u{03C3}\u{00B2}_s + \u{03C3}\u{00B2}_e). ",
         "\u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4}(VAR) = 4\u{BCC0}\u{C218} VAR(\u{C2DC}\u{CC28} 1, Cholesky \u{BBF8}\u{AD6D} \u{2192} \u{D55C}\u{AD6D}) 10\u{C77C} \u{C608}\u{CE21}\u{C624}\u{CC28} \u{BD84}\u{C0B0}\u{BD84}\u{D574}\u{C5D0}\u{C11C} \u{BBF8}\u{AD6D} \u{B450} \u{CDA9}\u{ACA9}\u{C758} \u{BE44}\u{C728}. ",
         "\u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4}(GARCH) = \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9}\u{ACFC}, \u{C2DD} (1)\u{C5D0}\u{C11C} \u{03B2}\u{C640} \u{C0C1}\u{C218}\u{D56D}\u{C744} \u{C5F0}\u{B3C4}\u{B9C8}\u{B2E4} \u{B454} \u{D68C}\u{ADC0} \u{C794}\u{CC28}\u{C758} GARCH(1,1)-t \u{C870}\u{AC74}\u{BD80} \u{BD84}\u{C0B0}\u{C744} \u{C5F0}\u{B3C4}\u{BCC4} \u{03B2}\u{C640} \u{ACB0}\u{D569}\u{D55C} \u{B0A0}\u{B9C8}\u{B2E4}\u{C758} \u{BD84}\u{C0B0} \u{BE44}\u{C728}\u{C758} \u{AE30}\u{AC04} \u{D3C9}\u{ADE0}(\u{CE21}\u{C815} \u{BC29}\u{C2DD}\u{C740} \u{CD94}\u{C815} \u{C804}\u{C5D0} \u{C815}\u{D588}\u{ACE0} \u{AE30}\u{AC04} \u{D3C9}\u{ADE0}\u{C740} \u{BD84}\u{D574} \u{ACB0}\u{ACFC}\u{B97C} \u{BCF8} \u{B4A4} \u{ACC4}\u{C0B0}\u{D55C} \u{C11C}\u{C220}\u{C801} \u{CE21}\u{C815}, \u{AC80}\u{C815} \u{C5C6}\u{C74C}). ",
         "(b) \u{C2DD} (3)\u{C758} \u{B85C}\u{C9D3} \u{BD84}\u{D574}: C_s = \u{0394}log \u{03C3}\u{00B2}_s, C_\u{03B2} = 2\u{0394}log|\u{03B2}|, C_e = \u{2212}\u{0394}log \u{03C3}\u{00B2}_e (2020\u{B144}\u{B300} \u{2212} 2010\u{B144}\u{B300}). C_e < 0\u{C740} \u{D55C}\u{AD6D} \u{ACE0}\u{C720} \u{BCC0}\u{B3D9}\u{C774} \u{CEE4}\u{C838} \u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4}\u{B97C} \u{C904}\u{C600}\u{B2E4}\u{B294} \u{B73B}\u{C774}\u{B2E4}. L1\u{C740} %p, L2\u{2013}L5\u{B294} \u{B85C}\u{C9D3} \u{B2E8}\u{C704}\u{B2E4}. \u{C774}\u{B3D9} \u{BE14}\u{B85D} \u{BD80}\u{D2B8}\u{C2A4}\u{D2B8}\u{B7A9}(20\u{C77C}, 1,999\u{D68C}) 95% \u{BC31}\u{BD84}\u{C704} \u{AD6C}\u{AC04}\u{ACFC} \u{ADC0}\u{BB34}\u{AC00}\u{C124}\u{B85C} \u{C62E}\u{AE34} \u{BD84}\u{D3EC}\u{C758} p. ",
         "L2\u{00B7}L5\u{B294} \u{B2E8}\u{CE21}, L3\u{00B7}L4\u{B294} \u{C591}\u{CE21}. Holm\u{C740} L2\u{2013}L5 \u{00D7} \u{B9CC}\u{AE30} 2 = 8\u{AC1C}\u{C5D0} \u{C801}\u{C6A9}(\u{AD75}\u{AC8C} = Holm p < 0.05). L1\u{C740} \u{AC00}\u{C124}\u{C744} \u{C815}\u{D560} \u{B54C} \u{C774}\u{BBF8} \u{C54C}\u{B824}\u{C9C4} \u{BC29}\u{D5A5}(1\u{C808})\u{C758} \u{D655}\u{C778}\u{C774}\u{B77C} \u{BCF4}\u{C815}\u{C5D0}\u{C11C} \u{BE80}\u{B2E4}.",
         src("res$part5$period_stats, $tests, $var_fevd")))

cy <- P5$cond_vr_year[P5$cond_vr_year$target == "k10" & P5$cond_vr_year$year >= 2011, ]
# Recenter on the plotted years (2011-2026): the stored c_* use all years incl. 2010, whose near-zero
# 10y beta (0.02) pulls the geometric mean down and shifts the beta line up by about 0.3.
cy$c_s    <- log(cy$mean_h_s / mean(cy$mean_h_s))
cy$c_beta <- 2 * log(abs(cy$beta) / exp(mean(log(abs(cy$beta)))))
cy$c_e    <- -log(cy$mean_h_e / mean(cy$mean_h_e))
W4 <- 1000; H4 <- 380
ax_c <- list(x0 = 70, x1 = 470, y0 = 50, y1 = 320, ymax = 0.3)
ax_d <- list(x0 = 560, x1 = 975, y0 = 50, y1 = 320, ymin = -1.5, ymax = 1.5)
pxc <- function(d) ax_c$x0 + (as.numeric(d) - rd0) / (rd1 - rd0) * (ax_c$x1 - ax_c$x0); pyc <- function(v) ax_c$y1 - v / ax_c$ymax * (ax_c$y1 - ax_c$y0)
pxd <- function(y) ax_d$x0 + (y - 2011) / (2026 - 2011) * (ax_d$x1 - ax_d$x0)
pyd <- function(v) ax_d$y1 - (pmin(pmax(v, ax_d$ymin), ax_d$ymax) - ax_d$ymin) / (ax_d$ymax - ax_d$ymin) * (ax_d$y1 - ax_d$y0)
GRN <- "#1f8a4c"
svgD <- paste0(
  "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 ", W4, " ", H4, "' font-family=\"'Noto Serif KR','AppleMyungjo',serif\">",
  "<rect width='", W4, "' height='", H4, "' fill='#ffffff'/>",
  paste0(sapply(seq(0, ax_c$ymax, 0.1), function(v) paste0(ln(ax_c$x0, pyc(v), ax_c$x1, pyc(v), if (v == 0) GRY else "#e4e3dd", 1),
    tx(ax_c$x0 - 8, pyc(v) + 5, paste0(round(100 * v), "%"), 15, 400, MUTE, "end"))), collapse = ""),
  paste0(sapply(seq(2014, 2026, 4), function(y) { x <- pxc(as.Date(paste0(y, "-01-01"))); paste0(ln(x, ax_c$y1, x, ax_c$y1 + 5, MUTE, 1), tx(x, ax_c$y1 + 24, y, 15, 400, MUTE)) }), collapse = ""),
  tx((ax_c$x0 + ax_c$x1) / 2, ax_c$y1 + 46, "1,000\u{C77C} \u{CC3D}\u{C758} \u{B05D} \u{B0A0}\u{C9DC}", 15, 400, MUTE), ytx(16, (ax_c$y0 + ax_c$y1) / 2, "\u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4}"),
  tx(ax_c$x0, 24, "(a) VAR \u{BD84}\u{C0B0}\u{BD84}\u{D574}\u{C758} \u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4} (\u{B864}\u{B9C1})", 17, 700, INK, "start"),
  pline(pxc(rf$end_date), pyc(rf$us_share_kr3), KR, 1.8), pline(pxc(rf$end_date), pyc(rf$us_share_kr10), US, 1.8),
  ln(ax_c$x0 + 10, ax_c$y0 + 6, ax_c$x0 + 40, ax_c$y0 + 6, KR, 2.4), tx(ax_c$x0 + 46, ax_c$y0 + 11, "3\u{B144}\u{BB3C}", 15, 700, KR, "start"),
  ln(ax_c$x0 + 110, ax_c$y0 + 6, ax_c$x0 + 140, ax_c$y0 + 6, US, 2.4), tx(ax_c$x0 + 146, ax_c$y0 + 11, "10\u{B144}\u{BB3C}", 15, 700, US, "start"),
  paste0(sapply(seq(ax_d$ymin, ax_d$ymax, 0.5), function(v) paste0(ln(ax_d$x0, pyd(v), ax_d$x1, pyd(v), if (v == 0) GRY else "#e4e3dd", 1),
    tx(ax_d$x0 - 8, pyd(v) + 5, formatC(v, format = "f", digits = 1), 15, 400, MUTE, "end"))), collapse = ""),
  paste0(sapply(seq(2011, 2026, 3), function(y) tx(pxd(y), ax_d$y1 + 24, y, 15, 400, MUTE)), collapse = ""),
  tx((ax_d$x0 + ax_d$x1) / 2, ax_d$y1 + 46, "\u{C5F0}\u{B3C4}", 15, 400, MUTE), ytx(ax_d$x0 - 54, (ax_d$y0 + ax_d$y1) / 2, "2011\u{2013}2026\u{B144} \u{D3C9}\u{ADE0} \u{B300}\u{BE44} \u{B85C}\u{ADF8} \u{CC28}\u{C774}"),
  tx(ax_d$x0, 24, "(b) 10\u{B144}\u{BB3C} \u{C5F0}\u{B3C4}\u{BCC4} \u{BD84}\u{D574}", 17, 700, INK, "start"),
  pline(pxd(cy$year), pyd(cy$c_s), US, 2.2), pline(pxd(cy$year), pyd(cy$c_beta), KR, 2.2), pline(pxd(cy$year), pyd(cy$c_e), GRN, 2.2, "6 4"),
  ln(ax_d$x0 + 10, ax_d$y0 + 6, ax_d$x0 + 40, ax_d$y0 + 6, US, 2.4), tx(ax_d$x0 + 46, ax_d$y0 + 11, "\u{CDA9}\u{ACA9} \u{D06C}\u{AE30}", 15, 700, US, "start"),
  ln(ax_d$x0 + 135, ax_d$y0 + 6, ax_d$x0 + 165, ax_d$y0 + 6, KR, 2.4), tx(ax_d$x0 + 171, ax_d$y0 + 11, "\u{C804}\u{C774} \u{ACC4}\u{C218}", 15, 700, KR, "start"),
  ln(ax_d$x0 + 260, ax_d$y0 + 6, ax_d$x0 + 290, ax_d$y0 + 6, GRN, 2.4, "6 4"), tx(ax_d$x0 + 296, ax_d$y0 + 11, "\u{D55C}\u{AD6D} \u{ACE0}\u{C720} \u{BCC0}\u{B3D9}", 15, 700, GRN, "start"),
  "</svg>")
TD <- sub("<figure class='tbl'>", "<figure class='tbl tight'>", TD, fixed = TRUE)
FIGD_SVG <- "output/figures/paper_figure3_us_share.svg"
writeLines(svgD, FIGD_SVG, useBytes = TRUE)
FD <- paste0("<figure class='fig'><figcaption>\u{ADF8}\u{B9BC} 3. \u{B192}\u{C544}\u{C9C4} \u{BBF8}\u{AD6D} \u{C758}\u{C874}\u{B3C4}\u{C640} \u{ADF8} \u{AD6C}\u{C131}</figcaption>",
             "<img src='../figures/paper_figure3_us_share.svg'><p class='note'>",
             "(a) 4\u{BCC0}\u{C218} VAR(\u{C2DC}\u{CC28} ", P4$var_model$lag_bic, ")\u{B97C} 1,000\u{C77C} \u{CC3D}\u{C73C}\u{B85C} 20\u{C77C}\u{B9C8}\u{B2E4} \u{CD94}\u{C815}\u{D55C} 10\u{C77C} \u{C608}\u{CE21}\u{C624}\u{CC28} \u{BD84}\u{C0B0}\u{BD84}\u{D574}\u{C5D0}\u{C11C} \u{BBF8}\u{AD6D} \u{B450} \u{CDA9}\u{ACA9}\u{C758} \u{BE44}\u{C728}. ",
             "(b) \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9}\u{ACFC} \u{C2DD} (1) \u{C794}\u{CC28}\u{C758} GARCH(1,1)-t \u{C870}\u{AC74}\u{BD80} \u{BD84}\u{C0B0}\u{C758} \u{C5F0}\u{D3C9}\u{ADE0}\u{ACFC} \u{C5F0}\u{B3C4}\u{BCC4} \u{C804}\u{C774} \u{ACC4}\u{C218}\u{B85C} \u{AD6C}\u{D55C} \u{C138} \u{C694}\u{C778}: \u{CDA9}\u{ACA9} \u{D06C}\u{AE30} = log(\u{C5F0}\u{D3C9}\u{ADE0} \u{03C3}\u{00B2}_s(t) / 2011\u{2013}2026\u{B144} \u{D3C9}\u{ADE0}), \u{C804}\u{C774} \u{ACC4}\u{C218} = 2 log(|\u{03B2}_\u{C5F0}\u{B3C4}| / 2011\u{2013}2026\u{B144} \u{AE30}\u{D558}\u{D3C9}\u{ADE0}), \u{D55C}\u{AD6D} \u{ACE0}\u{C720} \u{BCC0}\u{B3D9} = \u{2212}log(\u{C5F0}\u{D3C9}\u{ADE0} \u{03C3}\u{00B2}_e(t) / 2011\u{2013}2026\u{B144} \u{D3C9}\u{ADE0}). ",
             "\u{C138} \u{AC12}\u{C758} \u{D569}\u{C740} \u{ADF8}\u{D574} \u{BD84}\u{C0B0} \u{BE44}\u{C728} \u{B85C}\u{C9D3}\u{C774} 2011\u{2013}2026\u{B144} \u{D3C9}\u{ADE0} \u{C218}\u{C900}\u{C5D0}\u{C11C} \u{B5A8}\u{C5B4}\u{C9C4} \u{C815}\u{B3C4}\u{B2E4}(\u{D55C}\u{AD6D} \u{ACE0}\u{C720} \u{BCC0}\u{B3D9}\u{C774} \u{CEE4}\u{C9C0}\u{BA74} \u{C74C}\u{C218}). 2010\u{B144}\u{C740} 10\u{B144}\u{BB3C} \u{C804}\u{C774} \u{ACC4}\u{C218}\u{AC00} 0\u{C5D0} \u{AC00}\u{AE4C}\u{C6CC}(0.02) \u{ADF8}\u{B9BC}\u{ACFC} \u{AE30}\u{C900} \u{D3C9}\u{ADE0}\u{C5D0}\u{C11C} \u{BAA8}\u{B450} \u{BE90}\u{B2E4}. \u{00B1}1.5\u{C5D0}\u{C11C} \u{C798}\u{B790}\u{B2E4}.",
             src("res$part5$cond_vr_year, res$part4$var_model$rolling_fevd"), "</p></figure>")

# ---- design v9: paper table 4 (persistence), figure 4 (cumulative responses), table 5 (variance channel) --------------------------------
P6 <- res$part6
stopifnot(!is.null(P6))
mt6 <- P6$tests; cr6 <- P6$cirf; dr6 <- P6$direct; gc6 <- P6$variance_channel
cv6 <- function(tg, per, h) cr6$cirf[cr6$target == tg & cr6$period == per & cr6$h == h]
pq <- function(r) paste0(fpb(r$p), " (", bold_if(fpb(r$p_holm), r$p_holm < 0.05), ")")
m_row <- function(lab, val, test = NULL, lp = FALSE) { cells <- lab
  for (tg in c("k3", "k10")) {
    e <- val(tg, "2010-2019"); l <- val(tg, "2020-2026")
    if (!is.null(test)) { r <- mt6[startsWith(mt6$test, test) & mt6$target == tg, ]
      cells <- c(cells, f(e, 3), f(l, 3), paste0(f(r$estimate, 3), " ", ci_txt(r$lo, r$hi)), pq(r))
    } else if (lp) { r <- dr6[dr6$target == tg & dr6$h == 10, ]
      cells <- c(cells, f(e, 3), f(l, 3), paste0(f(r$diff, 3), " (z ", f(r$z, 2), ")"), fpb(r$p_one))
    } else cells <- c(cells, f(e, 3), f(l, 3), f(l - e, 3), "\u{2013}") }
  tr(cells) }
TM <- tbl(c(th_span(c("", "3\u{B144}\u{BB3C} (\u{2190} \u{BBF8} 2\u{B144})", "10\u{B144}\u{BB3C} (\u{2190} \u{BBF8} 10\u{B144})"), c(1, 4, 4)),
            tr(c("", "2010\u{2013}19", "2020\u{2013}26", "\u{CC28}\u{C774} [95% \u{AD6C}\u{AC04}]", "p (Holm p)", "2010\u{2013}19", "2020\u{2013}26", "\u{CC28}\u{C774} [95% \u{AD6C}\u{AC04}]", "p (Holm p)"), "th")),
  c(m_row("\u{B2E4}\u{C74C} \u{B0A0} \u{BC18}\u{C751} CIRF(1)", function(tg, k) cv6(tg, k, 1)),
    m_row("<b>M1</b> 10\u{C77C} \u{B204}\u{C801} CIRF(10)", function(tg, k) cv6(tg, k, 10), "M1"),
    m_row("<b>M2</b> \u{CCAB}\u{B0A0} \u{B4A4} \u{CD94}\u{AC00} \u{BC18}\u{C751} A = CIRF(10) \u{2212} CIRF(1)", function(tg, k) cv6(tg, k, 10) - cv6(tg, k, 1), "M2"),
    m_row("\u{C9C1}\u{C811} \u{B2E4}\u{B2E8}\u{ACC4} \u{D68C}\u{ADC0} 10\u{C77C} \u{B204}\u{C801} (\u{D655}\u{C778})", function(tg, k) dr6[dr6$target == tg & dr6$h == 10, if (k == "2010-2019") "b_early" else "b_late"], lp = TRUE)),
  "\u{D45C} 4. \u{AE30}\u{AC04}\u{BCC4} \u{B204}\u{C801} \u{BC18}\u{C751}\u{ACFC} \u{C9C0}\u{C18D}\u{C131} \u{AC80}\u{C815}",
  paste0("4\u{BCC0}\u{C218} VAR(\u{C2DC}\u{CC28} ", res$part4$var_model$lag_bic, ")\u{B97C} \u{AE30}\u{AC04}\u{B9C8}\u{B2E4} \u{CD94}\u{C815}\u{D558}\u{ACE0}, \u{C9DD} \u{BBF8}\u{AD6D} \u{AE08}\u{B9AC}\u{B97C} Cholesky \u{C21C}\u{C11C} \u{B9E8} \u{C55E}\u{C5D0} \u{B450}\u{C5B4} \u{ADF8} \u{AE08}\u{B9AC}\u{AC00} \u{CCAB}\u{B0A0} 1bp \u{C6C0}\u{C9C1}\u{C774}\u{B294} \u{CDA9}\u{ACA9}\u{C5D0} \u{B300}\u{D55C} \u{AD6D}\u{ACE0}\u{CC44}\u{C758} h\u{C77C} \u{B204}\u{C801} \u{BC18}\u{C751} CIRF(h)\u{B97C} \u{AD6C}\u{D55C}\u{B2E4}. ",
         "M1\u{C740} \u{B2E8}\u{CE21}, M2\u{B294} \u{C591}\u{CE21}\u{C774}\u{BA70} \u{C774}\u{B3D9} \u{BE14}\u{B85D} \u{BD80}\u{D2B8}\u{C2A4}\u{D2B8}\u{B7A9}(20\u{C77C}, 1,999\u{D68C}) 95% \u{BC31}\u{BD84}\u{C704} \u{AD6C}\u{AC04}\u{ACFC} \u{ADC0}\u{BB34}\u{AC00}\u{C124}\u{B85C} \u{C62E}\u{AE34} \u{BD84}\u{D3EC}\u{C758} p\u{B2E4}. Holm\u{C740} M1\u{2013}M2 \u{00D7} \u{B9CC}\u{AE30} 2 = 4\u{AC1C}(\u{AD75}\u{AC8C} = Holm p < 0.05). ",
         "\u{B2E8}\u{C704}\u{B294} \u{BBF8}\u{AD6D} 1bp\u{B2F9} bp\u{B2E4}. \u{B9C8}\u{C9C0}\u{B9C9} \u{D589}\u{C740} 100\u{00B7}(y(t+h) \u{2212} y(t))\u{B97C} \u{C2DD} (1)\u{C758} \u{C124}\u{BA85}\u{BCC0}\u{C218}\u{C5D0} \u{AE30}\u{AC04}\u{B9C8}\u{B2E4} \u{D68C}\u{ADC0}\u{D55C} \u{ACC4}\u{C218}(HAC \u{C2DC}\u{CC28} max(9, h), \u{AE30}\u{AC04} \u{ACBD}\u{ACC4}\u{B97C} \u{B118}\u{B294} \u{AD00}\u{CE21} \u{C81C}\u{C678})\u{C774}\u{BA70}, z\u{B294} \u{B450} \u{AE30}\u{AC04} \u{CC28}\u{C774}, p\u{B294} \u{B2E8}\u{CE21}\u{C774}\u{B2E4}.",
         src("res$part6$tests, $cirf, $direct")))
TM <- sub("<figure class='tbl'>", "<figure class='tbl tight'>", TM, fixed = TRUE)

W5 <- 1000; H5 <- 380
ax5 <- list(list(x0 = 70, x1 = 470, tg = "k3", ttl = "(a) \u{AD6D}\u{ACE0} 3\u{B144} \u{2190} \u{BBF8} 2\u{B144}"), list(x0 = 575, x1 = 975, tg = "k10", ttl = "(b) \u{AD6D}\u{ACE0} 10\u{B144} \u{2190} \u{BBF8} 10\u{B144}"))
y50 <- 50; y51 <- 320; ymx5 <- 0.6
py5 <- function(v) y51 - v / ymx5 * (y51 - y50)
px5 <- function(a, h) a$x0 + (h - 1) / 9 * (a$x1 - a$x0)
band <- function(a, d, col) sprintf("<path d='M%s Z' fill='%s' fill-opacity='0.16' stroke='none'/>",
  paste(sprintf("%.1f,%.1f", c(px5(a, d$h), rev(px5(a, d$h))), c(py5(d$hi90), rev(py5(d$lo90)))), collapse = " L"), col)
dots <- function(a, h, v, col) paste0(sprintf("<circle cx='%.1f' cy='%.1f' r='4' fill='#ffffff' stroke='%s' stroke-width='1.8'/>", px5(a, h), py5(v), col), collapse = "")
panel5 <- function(a) { dE <- cr6[cr6$target == a$tg & cr6$period == "2010-2019", ]; dL <- cr6[cr6$target == a$tg & cr6$period == "2020-2026", ]
  dd <- dr6[dr6$target == a$tg, ]
  paste0(
    paste0(sapply(seq(0, ymx5, 0.1), function(v) paste0(ln(a$x0, py5(v), a$x1, py5(v), if (v == 0) GRY else "#e4e3dd", 1),
      tx(a$x0 - 8, py5(v) + 5, formatC(v, format = "f", digits = 1), 15, 400, MUTE, "end"))), collapse = ""),
    paste0(sapply(1:10, function(h) tx(px5(a, h), y51 + 24, h, 15, 400, MUTE)), collapse = ""),
    tx((a$x0 + a$x1) / 2, y51 + 46, "h (\u{D55C}\u{AD6D} \u{AC70}\u{B798}\u{C77C})", 15, 400, MUTE),
    tx(a$x0, 24, a$ttl, 17, 700, INK, "start"), if (a$tg == "k3") ytx(16, (y50 + y51) / 2, "\u{B204}\u{C801} \u{BC18}\u{C751} (bp)") else "",
    band(a, dE, KR), band(a, dL, US),
    pline(px5(a, dE$h), py5(dE$cirf), KR, 2.4), pline(px5(a, dL$h), py5(dL$cirf), US, 2.4),
    dots(a, dd$h, dd$b_early, KR), dots(a, dd$h, dd$b_late, US)) }
svg5 <- paste0(
  "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 ", W5, " ", H5, "' font-family=\"'Noto Serif KR','AppleMyungjo',serif\">",
  "<rect width='", W5, "' height='", H5, "' fill='#ffffff'/>", panel5(ax5[[1]]), panel5(ax5[[2]]),
  ln(ax5[[1]]$x0 + 10, y50 + 6, ax5[[1]]$x0 + 40, y50 + 6, KR, 2.4), tx(ax5[[1]]$x0 + 46, y50 + 11, "2010\u{2013}19", 15, 700, KR, "start"),
  ln(ax5[[1]]$x0 + 130, y50 + 6, ax5[[1]]$x0 + 160, y50 + 6, US, 2.4), tx(ax5[[1]]$x0 + 166, y50 + 11, "2020\u{2013}26", 15, 700, US, "start"),
  sprintf("<circle cx='%g' cy='%g' r='4' fill='#ffffff' stroke='%s' stroke-width='1.8'/>", ax5[[1]]$x0 + 265, y50 + 6, MUTE),
  tx(ax5[[1]]$x0 + 276, y50 + 11, "\u{C9C1}\u{C811} \u{B2E4}\u{B2E8}\u{ACC4} \u{D68C}\u{ADC0}", 15, 400, MUTE, "start"),
  "</svg>")
FIGM_SVG <- "output/figures/paper_figure4_persistence.svg"
writeLines(svg5, FIGM_SVG, useBytes = TRUE)
FM <- paste0("<figure class='fig'><figcaption>\u{ADF8}\u{B9BC} 4. \u{BBF8}\u{AD6D} 1bp \u{CDA9}\u{ACA9}\u{C5D0} \u{B300}\u{D55C} \u{AD6D}\u{ACE0}\u{CC44}\u{C758} \u{B204}\u{C801} \u{BC18}\u{C751}, \u{AE30}\u{AC04}\u{BCC4}</figcaption>",
             "<img src='../figures/paper_figure4_persistence.svg'><p class='note'>",
             "\u{C120} = \u{AE30}\u{AC04}\u{BCC4} VAR\u{C758} \u{B204}\u{C801} \u{BC18}\u{C751} CIRF(h), \u{B760} = \u{AC01} \u{AE30}\u{AC04} CIRF(h)\u{C758} \u{BE14}\u{B85D} \u{BD80}\u{D2B8}\u{C2A4}\u{D2B8}\u{B7A9} 90% \u{AD6C}\u{AC04}(5\u{2013}95% \u{BD84}\u{C704}), \u{C810} = \u{AC19}\u{C740} \u{AE30}\u{AC04}\u{C758} \u{C9C1}\u{C811} \u{B2E4}\u{B2E8}\u{ACC4} \u{D68C}\u{ADC0} \u{ACC4}\u{C218}. \u{B2E8}\u{C704}\u{B294} \u{BBF8}\u{AD6D} 1bp\u{B2F9} bp. \u{D45C} 4\u{C758} 95% \u{AD6C}\u{AC04}\u{C740} \u{B450} \u{AE30}\u{AC04}\u{C758} \u{CC28}\u{C774}\u{C5D0} \u{B300}\u{D55C} \u{AC83}\u{C774}\u{B77C} \u{C774} \u{B760}\u{C640} \u{B2E4}\u{B974}\u{B2E4}.",
             src("res$part6$cirf, $direct"), "</p></figure>")

g_row <- function(i) { r <- gc6[i, ]
  tr(c(if (r$period == "2010-2019") tg_short_ko[r$target] else "", c("2010-2019" = "2010\u{2013}19", "2020-2026" = "2020\u{2013}26")[r$period],
       f(r$omega, 3), f(r$persistence, 3), paste0(f(r$c, 3), " <span class='se'>(", if (r$c < 1e-4) "\u{2013}" else f(r$se_c, 3), ")</span>"),   # no se at the boundary c = 0
       bold_if(fpb(r$lr_p), r$lr_p < 0.05), paste0(f(100 * r$VS, 1), "%"), f(r$E_h, 1), f(r$var_e_ols, 1))) }
TG <- tbl(tr(c("", "\u{AE30}\u{AC04}", "\u{03C9} (bp\u{00B2})", "a + b", "c (\u{AC15}\u{AC74} \u{D45C}\u{C900}\u{C624}\u{CC28})", "c = 0 LR p", "\u{BCC0}\u{B3D9}\u{C131} \u{ACBD}\u{B85C} \u{BAAB} VS", "\u{D568}\u{C758}\u{B41C} \u{C7A5}\u{AE30} \u{D3C9}\u{ADE0} \u{BD84}\u{C0B0} E[\u{03C3}\u{00B2}] (bp\u{00B2})", "\u{D68C}\u{ADC0} \u{C794}\u{CC28} \u{BD84}\u{C0B0} (bp\u{00B2})"), "th"),
  sapply(seq_len(nrow(gc6)), g_row),
  "\u{D45C} 5. \u{AE30}\u{AC04}\u{BCC4} GARCH-X: \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9}\u{C774} \u{AD6D}\u{ACE0}\u{CC44} \u{BCC0}\u{B3D9}\u{C131}\u{C5D0} \u{C8FC}\u{B294} \u{C601}\u{D5A5}",
  paste0("\u{C2DD} (5)\u{B97C} \u{AE30}\u{AC04}\u{B9C8}\u{B2E4} \u{CD94}\u{C815}(\u{D3C9}\u{ADE0}\u{C2DD} = \u{C2DD} (1), Student t). c\u{B294} \u{B2E4}\u{C74C} \u{B0A0} \u{BD84}\u{C0B0}\u{C5D0} \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9}\u{00B2} / 100\u{C774} \u{B354}\u{D558}\u{B294} \u{D06C}\u{AE30}\u{C774}\u{ACE0}, c \u{2265} 0 \u{C81C}\u{C57D} \u{B54C}\u{BB38}\u{C5D0} LR \u{AC80}\u{C815}\u{C740} \u{03C7}\u{0304}\u{00B2}(50:50)\u{B2E4}(\u{BCF4}\u{C815} \u{C5C6}\u{C74C}, \u{AD75}\u{AC8C} = p < 0.05). \u{D310}\u{C815}\u{C740} LR p\u{B85C} \u{D558}\u{ACE0}, c = 0\u{C5D0} \u{BD99}\u{C740} \u{CE78}\u{C740} \u{D45C}\u{C900}\u{C624}\u{CC28}\u{B97C} \u{D45C}\u{C2DC}\u{D558}\u{C9C0} \u{C54A}\u{B294}\u{B2E4}. ",
         "VS = c\u{00B7}E[x] / (\u{03C9} + c\u{00B7}E[x])\u{B294} \u{C815}\u{C0C1} GARCH-X\u{C758} \u{C7A5}\u{AE30} \u{D3C9}\u{ADE0} \u{BD84}\u{C0B0} \u{AC00}\u{C6B4}\u{B370} \u{BBF8}\u{AD6D} \u{CDA9}\u{ACA9}\u{C774} \u{BCC0}\u{B3D9}\u{C131} \u{ACBD}\u{B85C}\u{B85C} \u{B9CC}\u{B4E0} \u{BAAB}(\u{BCC0}\u{B3D9}\u{C131} \u{ACBD}\u{B85C} \u{BAAB})\u{C774}\u{B2E4}. \u{D568}\u{C758}\u{B41C} E[\u{03C3}\u{00B2}] = (\u{03C9} + c\u{00B7}E[x]) / (1 \u{2212} a \u{2212} b)\u{B97C} \u{C624}\u{B978}\u{CABD} \u{C5F4}\u{C758} \u{D68C}\u{ADC0} \u{C794}\u{CC28} \u{BD84}\u{C0B0}(\u{D45C} 3 \u{03C3}e\u{C758} \u{C81C}\u{ACF1})\u{ACFC} \u{BE44}\u{AD50}\u{D55C}\u{B2E4}. 3\u{B144}\u{BB3C} 2020\u{2013}26\u{C758} VS\u{B294} E[\u{03C3}\u{00B2}]\u{AC00} \u{D68C}\u{ADC0} \u{C794}\u{CC28} \u{BD84}\u{C0B0}\u{C758} \u{B450} \u{BC30}\u{C5EC}\u{C11C} \u{BD88}\u{C548}\u{C815}\u{D558}\u{B2E4}. ",
         "\u{BAA8}\u{B4E0} \u{C801}\u{D569}\u{C774} \u{C218}\u{B834}\u{D588}\u{ACE0} \u{D45C}\u{C900}\u{D654} \u{C794}\u{CC28}\u{C640} \u{ADF8} \u{C81C}\u{ACF1}\u{C758} Ljung\u{2013}Box(10) p \u{2265} 0.17.",
         src("res$part6$variance_channel")))
TG <- sub("<figure class='tbl'>", "<figure class='tbl tight'>", TG, fixed = TRUE)

# ---- appendix A3 (11-29): model diagnostics for the main text ------------------------------------
dgm <- res$diagnostics; gcx <- res$part6$variance_channel; vrt <- res$part6$var_roots; cox <- res$part4$coint
gcell <- function(tg, col) paste(f(gcx[[col]][gcx$target == tg & gcx$period == "2010-2019"], 3),
                                 f(gcx[[col]][gcx$target == tg & gcx$period == "2020-2026"], 3), sep = " / ")
gpz <- function(tg) paste(sapply(c("2010-2019", "2020-2026"), function(k) {
  r <- gcx[gcx$target == tg & gcx$period == k, ]; paste0(fp(r$lb_z), ", ", fp(r$lb_z2)) }), collapse = " / ")
cocell <- function(i, st, cv, rj) paste0(f(cox[[st]][i], 2), " (", f(cox[[cv]][i], 2), ", ", ifelse(cox[[rj]][i], "\u{AE30}\u{AC01}", "\u{C720}\u{C9C0}"), ")")
vr1 <- vrt[vrt$lag == 1, ]; vr2 <- vrt[vrt$lag == 2, ]
TDX <- tbl(tr(c("\u{C810}\u{AC80}", "3\u{B144}\u{BB3C}", "10\u{B144}\u{BB3C}"), "th"),
  c(tr(c("\u{C2DD} (1) \u{C794}\u{CC28} Ljung\u{2013}Box Q(10) p", fp(dgm$eq1_lb_p[dgm$target == "k3"]), fp(dgm$eq1_lb_p[dgm$target == "k10"]))),
    tr(c("\u{C2DD} (1) \u{C794}\u{CC28} ARCH LM(5) \u{D1B5}\u{ACC4}\u{B7C9} (p)", paste0(f(dgm$eq1_arch_lm5[dgm$target == "k3"], 1), " (", fp(dgm$eq1_arch_p[dgm$target == "k3"]), ")"),
         paste0(f(dgm$eq1_arch_lm5[dgm$target == "k10"], 1), " (", fp(dgm$eq1_arch_p[dgm$target == "k10"]), ")"))),
    tr(c("GARCH-X \u{D45C}\u{C900}\u{D654} \u{C794}\u{CC28} Ljung\u{2013}Box(10) p: u, u\u{00B2} (2010\u{B144}\u{B300} / 2020\u{B144}\u{B300})", gpz("k3"), gpz("k10")), cls = "sec"),
    tr(c("GARCH-X \u{C9C0}\u{C18D}\u{C131} a + b (2010\u{B144}\u{B300} / 2020\u{B144}\u{B300})", gcell("k3", "persistence"), gcell("k10", "persistence"))),
    tr(c("\u{ACF5}\u{C801}\u{BD84} Phillips\u{2013}Ouliaris Pz (5% \u{C784}\u{ACC4}\u{AC12}, \u{D310}\u{C815})", cocell(2, "po_stat", "po_cv5", "po_reject"), cocell(1, "po_stat", "po_cv5", "po_reject")), cls = "sec"),
    tr(c("\u{ACF5}\u{C801}\u{BD84} Johansen trace r = 0 (5% \u{C784}\u{ACC4}\u{AC12}, \u{D310}\u{C815})", cocell(2, "jo_r0", "jo_r0_cv5", "jo_reject_r0"), cocell(1, "jo_r0", "jo_r0_cv5", "jo_reject_r0"))),
    paste0("<tr class='sec'><td colspan='3'>VAR \u{C548}\u{C815}\u{C131}(4\u{BCC0}\u{C218}, \u{B450} \u{B9CC}\u{AE30} \u{ACF5}\u{D1B5}): \u{B3D9}\u{BC18}\u{D589}\u{B82C} \u{ACE0}\u{C720}\u{AC12}\u{C758} \u{CD5C}\u{B300} \u{C808}\u{B313}\u{AC12} \u{00B7} \u{C2DC}\u{CC28} 1: 2010\u{B144}\u{B300} ", f(vr1$early, 3), ", 2020\u{B144}\u{B300} ", f(vr1$late, 3),
           " \u{00B7} \u{C2DC}\u{CC28} 2: 2010\u{B144}\u{B300} ", f(vr2$early, 3), ", 2020\u{B144}\u{B300} ", f(vr2$late, 3), "</td></tr>")),
  "\u{D45C} A3. \u{BAA8}\u{D615} \u{C9C4}\u{B2E8}",
  paste0("\u{C2DD} (1)\u{C740} \u{C804}\u{CCB4} \u{D45C}\u{BCF8}, GARCH-X\u{B294} \u{C2DD} (5)\u{C758} \u{AE30}\u{AC04}\u{BCC4} \u{CD94}\u{C815}(2010\u{2013}2019\u{B144}, 2020\u{2013}2026\u{B144})\u{C774}\u{B2E4}. u\u{B294} \u{D45C}\u{C900}\u{D654} \u{C794}\u{CC28}\u{B2E4}. Ljung\u{2013}Box\u{C640} ARCH LM\u{C758} \u{ADC0}\u{BB34}\u{AC00}\u{C124}\u{C740} \u{C790}\u{AE30}\u{C0C1}\u{AD00} \u{C5C6}\u{C74C}, ARCH \u{D6A8}\u{ACFC} \u{C5C6}\u{C74C}\u{C774}\u{B2E4}. ",
         "\u{ACF5}\u{C801}\u{BD84}\u{C758} \u{ADC0}\u{BB34}\u{AC00}\u{C124}\u{C740} \u{ACF5}\u{C801}\u{BD84} \u{C5C6}\u{C74C}\u{C774}\u{ACE0}, \u{C9DD}\u{C740} \u{AD6D}\u{ACE0} 3\u{B144}\u{2013}\u{BBF8} 2\u{B144}, \u{AD6D}\u{ACE0} 10\u{B144}\u{2013}\u{BBF8} 10\u{B144} \u{AE08}\u{B9AC} \u{C218}\u{C900}\u{C774}\u{B2E4}. VAR\u{B294} \u{ACE0}\u{C720}\u{AC12} \u{C808}\u{B313}\u{AC12}\u{C774} \u{BAA8}\u{B450} 1\u{BCF4}\u{B2E4} \u{C791}\u{C73C}\u{BA74} \u{C548}\u{C815}\u{C774}\u{B2E4}.",
         src("diagnostics.csv", "table11e_part6_variance_channel.csv", "table11f_part6_var_roots.csv", "table9j_part4_cointegration.csv")))

css <- "
@page { size: A4; margin: 22mm 20mm; }
body { font-family: 'AppleMyungjo', 'Nanum Myeongjo', serif; font-size: 11pt; line-height: 1.3; color: #0b0b0b; background: #fff; }
h1 { font-family: 'Apple SD Gothic Neo', sans-serif; font-size: 15pt; margin: 0 0 4pt; }
.sub { font-family: 'Apple SD Gothic Neo', sans-serif; font-size: 9pt; color: #52514e; margin: 0 0 14pt; }
figure { margin: 0 0 18pt; break-inside: avoid; }
figcaption { font-family: 'Apple SD Gothic Neo', sans-serif; font-weight: 700; font-size: 10pt; margin: 0 0 5pt; }
table { border-collapse: collapse; width: 100%; font-family: 'Apple SD Gothic Neo', sans-serif; font-size: 8.6pt; font-variant-numeric: tabular-nums; }
th { border-bottom: 0.8px solid #0b0b0b; padding: 3pt 4pt; font-weight: 600; text-align: right; }
tr:first-child th { border-top: 1.4px solid #0b0b0b; }
th.grp { text-align: center; border-bottom: 0.5px solid #8a8984; }
th:first-child, td:first-child { text-align: left; }
td { padding: 2.4pt 4pt; text-align: right; }
tr:last-child td { border-bottom: 1.4px solid #0b0b0b; }
tr.sec td { padding-top: 6pt; } tr.joint td { border-top: 0.5px solid #c9c8c2; color: #3a3a38; }
tr.main td { background: #f3f3f0; } tr.ref td { color: #52514e; border-top: 0.5px solid #c9c8c2; }
.note { font-family: 'Apple SD Gothic Neo', sans-serif; font-size: 8pt; line-height: 1.4; color: #3a3a38; margin: 4pt 0 0; }
.tight td, .tight th { white-space: nowrap; padding-left: 3pt; padding-right: 3pt; }
.src { color: #8a8984; } .se { color: #5b5a55; font-size: 7.6pt; }
.fig img { display: block; width: 100%; border: 0.5px solid #e4e3dd; }
"
# paper order and numbering (tables built under older numbers get their caption number replaced)
relabel <- function(b, k, from = NULL, to = NULL) {
  b <- sub("<figcaption>(\u{D45C}|\u{ADF8}\u{B9BC}) [^.]+\\.", paste0("<figcaption>", k, "."), b)
  if (!is.null(from)) for (i in seq_along(from)) b <- gsub(from[i], to[i], b, fixed = TRUE)
  b }
html <- paste0("<!doctype html><html lang='ko'><head><meta charset='utf-8'><title>\u{B17C}\u{BB38} \u{D45C}\u{00B7}\u{ADF8}\u{B9BC}</title><style>", css, "</style></head><body>",
  "<h1>\u{B17C}\u{BB38} \u{D45C}\u{00B7}\u{ADF8}\u{B9BC} (\u{BCF8}\u{BB38} \u{C21C}\u{C11C})</h1>",
  "<p class='sub'>\u{C218}\u{CE58}\u{B294} \u{ACB0}\u{ACFC} \u{D30C}\u{C77C}(res)\u{C5D0}\u{C11C} \u{C790}\u{B3D9} \u{C0DD}\u{C131} \u{00B7} ", format(Sys.Date()), "</p>",
  F1, T1, T2, F2, TD, FD, TM, FM, TG, TA1, relabel(TA6, "\u{D45C} A2"), TDX, relabel(T3, "\u{D45C} B1", "\u{C2DD} (4)", "\u{C2DD} (B1)"),
  "</body></html>")
writeLines(html, OUT_HTML, useBytes = TRUE)
message("wrote ", OUT_HTML)

