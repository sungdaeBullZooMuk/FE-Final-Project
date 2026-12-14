# =============================================================================
# 05_paper_tables.R
# Renders the paper's figures 1-4 (output/figures/paper_figure*.svg) and all paper tables with
# their captions and notes (output/report/paper_tables.html, in paper order and numbering)
# from output/Team_result.RData.
# Run from "Final Project":  Rscript -e 'source("code/05_paper_tables.R", encoding = "EUC-KR")'
# Part 3 of the submission file (appended by 00_build_submission.R without the PDF step).
# =============================================================================
load("output/Team_result.RData")
stopifnot(!is.null(res$paper))
pt <- res$paper
OUT_HTML <- "output/report/paper_tables.html"
dir.create(dirname(OUT_HTML), recursive = TRUE, showWarnings = FALSE)
dir.create("output/figures", recursive = TRUE, showWarnings = FALSE)

f  <- function(x, d = 3) ifelse(is.na(x), "\u{2013}", formatC(x, format = "f", digits = d))
fp <- function(p) ifelse(is.na(p), "\u{2013}", ifelse(p < 0.001, "< 0.001", formatC(p, format = "f", digits = 3)))
bold_if <- function(txt, cond) ifelse(!is.na(cond) & cond, paste0("<b>", txt, "</b>"), txt)
tg_ko <- c(k3 = "3년물 (← 미 2년)", k10 = "10년물 (← 미 10년)")
tg_short_ko <- c(k3 = "3년물", k10 = "10년물")
hyp_ko <- c(H1 = "P1 정책 기대: s × G", H2 = "P2 외국인 수급: s\u{207A} × F", H3 = "P3 위험회피: s × V")
verdict_ko <- c("not rejected" = "기각 못 함", "spec-dependent" = "설정 의존",
                "significant (opposite sign)" = "유의 (예측과 반대 부호)", "significant (predicted sign)" = "유의 (예측 부호)")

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
src <- function(...) paste0("<br><span class='src'>출처: ", paste(..., sep = ", "), "</span>")
# "source:" line under a table or figure that shows raw data (journal convention; estimation results get none)
data_src <- function(x) paste0("</p><p class='note dsrc'><span class='nlab'>자료:</span> ", x)
SRC_RATES <- "한국은행 경제통계시스템(ECOS), 미국 연준 경제자료(FRED)"

# ---- table 1 --------------------------------------------------------------------------
t1 <- pt$table1
t1 <- t1[t1$variable %in% c("dy_kr3y", "dy_kr10y", "s_us2y", "s_us10y"), ]   # main-text variables only (11-29 trim)
lab1 <- c(dy_kr3y = "국고채 3년 일별 변화 Δy (bp)", dy_kr10y = "국고채 10년 일별 변화 Δy (bp)",
          s_us2y = "미 2년 충격 s (bp)", s_us10y = "미 10년 충격 s (bp)",
          abs_kr1y_gap = "|국고채 1년 \u{2212} 기준금리| (%p)", fut3_cum = "외국인 3년 선물 누적 순매수 (250일 z)", vix = "log VIX",
          "mon share (k3)" = "통화정책형 날 비율 mon = 1 (3년물 짝)", "mon share (k10)" = "통화정책형 날 비율 mon = 1 (10년물 짝)",
          "FLAT share (k3)" = "단기 주도 날 비율 FLAT = 1 (3년물 짝)", "FLAT share (k10)" = "단기 주도 날 비율 FLAT = 1 (10년물 짝)")
is_sh <- grepl("share", t1$variable)
t1$kurt <- res$desc$kurt[match(t1$variable, res$desc$variable)]      # kurtosis (normal = 3), from table1_descriptive
body1 <- sapply(seq_len(nrow(t1)), function(i) with(t1[i, ], tr(c(lab1[variable],
  if (is_sh[i]) c("", paste0(f(100 * mean, 1), "%"), "", "", "", "", "") else
    c(format(n, big.mark = ","), f(mean, 3), f(sd, 3), f(min, 2), f(median, 2), f(max, 2), f(kurt, 1))))))
T1 <- tbl(tr(c("변수", "N", "평균", "표준편차", "최소", "중앙값", "최대", "첨도"), "th"), body1,
  "표 1. 기술통계 (2010-01-04 ~ 2026-10-30, 한국 거래일 쌍)",
  paste0("Δy는 한국 t일 종가 → t+1일 종가 변화, s는 그사이 끝난 미국 거래일 변화의 합이다. 첨도는 정규분포에서 3이다. ",
         src("paper_table1.csv", "table1_descriptive.csv(첨도)"), data_src(SRC_RATES)))

# ---- table 2 --------------------------------------------------------------------------
t2 <- pt$table2
body2 <- sapply(seq_len(nrow(t2)), function(i) with(t2[i, ], tr(c(tg_short_ko[target],
  paste0(f(beta0), " (", f(t_beta0, 1), ")"), paste0(f(rho), " (", f(t_rho, 1), ")"), f(r2, 3), format(n, big.mark = ","),
  f(beta_up), f(beta_down), fp(p_up_eq_down), f(bp_per_10bp, 1), f(sd_dy_bp, 1),
  paste0(f(same_day_beta), " (", f(same_day_t, 1), ")")))))
T2 <- tbl(c(th_span(c("", "기준 모형 (1)", "상승·하락 분리", "크기 (bp)", "같은 날"), c(1, 4, 3, 2, 1)),
            tr(c("목표", "β (t)", "ρ (t)", "R²", "N", "β\u{207A}", "β\u{207B}", "같음 p", "미 10bp 충격의 전이", "Δy 표준편차", "Δy(t) 계수 (t)"), "th")),
  body2, "표 2. 기준 전이: 미국 금리 충격의 다음 날 국고채 전이",
  paste0("식 (1): Δy(t+1) = α + β s(t) + ρ Δy(t) + δ′D(t) + e(t+1). 3년물은 미 2년, 10년물은 미 10년 충격. D는 네 더미(한국 휴장, 미국 휴장, FOMC, 금통위). 괄호 안은 Newey\u{2013}West(시차 9) t값. β\u{207A}·β\u{207B}는 상승·하락 충격의 계수. 크기 칸은 미국 10bp 충격이 다음 날 국고채를 움직이는 크기(10β)와 국고채 일별 변화의 표준편차다(bp). ",
         "'같음 p'는 β\u{207A} = β\u{207B}의 HAC Wald 검정. ",
         "'같은 날'은 한국 t일 변화 Δy(t)를 s(t)에 회귀한 계수다. 미국 금리는 뉴욕 오후 3시 30분 무렵 값이라 s(t)의 일부는 한국 t일 장중에 일어난다(3.2절).",
         src("paper_table2.csv")))

# ---- table 3 (paper table B1) --------------------------------------------------------------------------
t3 <- pt$table3; j3 <- pt$table3_joint
body3 <- unlist(lapply(names(tg_ko), function(tg) {
  d <- t3[t3$target == tg, ]
  c(tr(c(paste0("<b>", tg_ko[tg], "</b>"), rep("", 7)), cls = "sec"),
    sapply(seq_len(nrow(d)), function(i) with(d[i, ], tr(c(hyp_ko[hyp],
      bold_if(f(est_A), holm_A < 0.05), fp(p_A), bold_if(fp(holm_A), holm_A < 0.05),
      bold_if(f(est_B), holm_B < 0.05), fp(p_B), bold_if(fp(holm_B), holm_B < 0.05), verdict_ko[verdict])))),
    with(j3[j3$target == tg, ], tr(c("결합 Wald χ²(3): 세 계수 = 0",
      f(W_A, 2), fp(p_A), fp(holm_A), f(W_B, 2), fp(p_B), fp(holm_B), ""), cls = "joint")))
}))
T3 <- tbl(c(th_span(c("", "설정 1: 추세 있음", "설정 2: 추세 없음", ""), c(1, 3, 3, 1)),
            tr(c("가설 (예측 부호 +)", "계수", "p", "Holm p", "계수", "p", "Holm p", "판정"), "th")),
  body3, "표 4. 사전 가설: 시장 조건에 따른 전이 차이",
  paste0("식 (4)의 상호작용 계수. 조건은 표준화했으므로 계수는 조건 1 표준편차당 전이 계수의 변화다. P2는 s를 상승(s\u{207A})·하락(s\u{207B})으로 나눈 식에서 s\u{207A} 항이다. ",
         "예측 부호는 +로 정했지만 전이를 키우는 경로와 줄이는 경로가 모두 있어 검정은 양측이다. Newey\u{2013}West(시차 9). Holm은 설정마다 6개 검정(가설 3 × 만기 2)에 적용한다. 굵게 = Holm p < 0.05. ",
         "판정 규칙: 설정 1·2 모두 통과하면 '유의', 하나만 통과하면 '설정 의존'. ",
         "결합 Wald 행의 계수 칸은 χ² 통계량이고, Holm은 만기 2개에 적용한다.", src("paper_tableB1.csv", "paper_tableB1_joint.csv")))

# ---- old table 4 (not in the paper; kept for the earlier draft, not written to the html) --------------------------------------------------------------------------
t4 <- pt$table4; n3 <- pt$table4_n3
test_ko <- c(N2 = "N2 s × FLAT > 0 (단측 t)", N3 = "N3 c_m > c_g (부호 붙인 LR)",
             N5 = "N5 M4 vs M1 (Clark\u{2013}West)", N7 = "N7 M4 vs M2 (GW 무조건부, 단측)")
eff_ko <- c(N2 = "s × FLAT 계수", N3 = "c_m \u{2212} c_g", N5 = "R²_OOS", N7 = "R²_OOS")
efmt <- function(code, x) if (code %in% c("N5", "N7")) paste0(f(100 * x, 2), "%") else f(x, 3)
codes <- unique(substr(t4$test, 1, 2))
body4 <- sapply(codes, function(cd) {
  cells <- c(test_ko[cd], eff_ko[cd])
  for (tg in names(tg_ko)) { r <- t4[substr(t4$test, 1, 2) == cd & t4$target == tg, ]
    cells <- c(cells, efmt(cd, r$effect_value), f(r$stat, 2), fp(r$p), bold_if(fp(r$p_holm), r$p_holm < 0.05)) }
  tr(cells) })
n3txt <- if (!is.null(n3)) paste0("N3의 성격별 c: 10년물 c_m ", f(n3$c_m[n3$target == "k10"], 2), " (", f(n3$se_c_m[n3$target == "k10"], 2), "), c_g ",
  f(n3$c_g[n3$target == "k10"], 2), " (", f(n3$se_c_g[n3$target == "k10"], 2), "); 3년물 c_m ", f(n3$c_m[n3$target == "k3"], 2),
  ", c_g ", f(n3$c_g[n3$target == "k3"], 2), ". ") else ""
T4 <- tbl(c(th_span(c("", "", "3년물", "10년물"), c(1, 1, 4, 4)),
            tr(c("검정 (미리 정한 예측)", "효과 지표", "효과", "통계량", "p", "Holm p", "효과", "통계량", "p", "Holm p"), "th")),
  body4, "표 5. 충격 성격: 미리 고정한 검정 8개",
  paste0("mon = 1은 미국 금리 변화와 같은 날 NASDAQ 수익률의 부호가 반대인 날(통화정책형, Hoek, Kamin & Yoldas 2022의 일별 근사), ",
         "FLAT = 1은 |Δ미 2년| > |Δ미 10년|인 날이다. N3는 GARCH(1,1)-X 분산식에 s²·mon과 s²·(1 \u{2212} mon)을 넣은 모형(Student-t). ",
         "N5·N7의 R²_OOS = 1 \u{2212} MSFE(M4)/MSFE(비교 모형), 1,000일 롤링. M1 = 기준, M2 = M1 + 조건 3개, M4 = M1 + mon. ",
         "Holm은 8개 검정(4 × 만기 2)에 함께 적용한다. 굵게 = Holm p < 0.05. ", n3txt,
         "1부(설정 A) 6개와 합친 14개 Holm에서도 10년물 N2(", fp(t4$p_holm_14[substr(t4$test, 1, 2) == "N2" & t4$target == "k10"]),
         ")와 N5(", fp(t4$p_holm_14[substr(t4$test, 1, 2) == "N5" & t4$target == "k10"]), ")는 통과한다.",
         src("paper_table4.csv", "paper_table4_n3.csv")))

# ---- old table 5 (not in the paper; kept for the earlier draft, not written to the html) --------------------------------------------------------------------------
t5 <- pt$table5
item_ko <- c("baseline: 10 bp US shock" = "기준 전이 (미 10bp 충격)",
             "change per +1 s.d. of H1 (spec A)" = "P1 |kr1y_gap| +1 표준편차일 때 변화",
             "change per +1 s.d. of H2 (spec A)" = "P2 외국인 선물 +1 표준편차일 때 변화 (미 금리 상승일)",
             "change per +1 s.d. of H3 (spec A)" = "P3 log VIX +1 표준편차일 때 변화",
             "growth-type day (mon = 0)" = "성장형 날 (mon = 0)", "monetary-type day (mon = 1)" = "통화정책형 날 (mon = 1)",
             "s.d. of daily KTB change" = "참고: 국고채 일별 변화의 표준편차")
ord5 <- c(1, 5, 6, 2, 4, 3, 7)
body5 <- sapply(ord5, function(i) with(t5[i, ], tr(c(item_ko[item], f(k3, 2), f(k10, 2)), cls = if (i == 7) "ref" else NULL)))
T5 <- tbl(tr(c("미국 금리 10bp 충격일 때 다음 날 국고채 변화 (bp)", "3년물", "10년물"), "th"), body5,
  "표 6. 경제적 크기",
  paste0("기준 전이 = 10 × β(표 2). 성장형·통화정책형 = 10 × 각 날의 전이 계수(s × mon을 넣은 식 N1. 효과를 본 뒤 정한 식이라 확증 검정에는 쓰지 않는다). ",
         "조건 행 = 10 × 상호작용 계수(설정 A, 표 4). 조건 효과와 성격 효과의 크기 비교는 검정이 아니다(직접 비교 N7은 표 5).",
         src("paper_table5.csv")))

# ---- old table 6 (not in the paper; kept for the earlier draft, not written to the html) --------------------------------------------------------------------------
t6 <- pt$table6
chk_ko <- function(x) {
  m <- c("Part 1 spec A" = "본 설정 A (trend)", "Part 1 spec B" = "설정 B (trend 없음)",
         "Part 1 spec C" = "설정 C (A + mon 통제)", "Part 1 spec D" = "설정 D (B + mon 통제)",
         "R1 shock us2y" = "R1 충격을 미 2년으로", "R1 shock us3y" = "R1 충격을 미 3년으로", "R1 shock us5y" = "R1 충격을 미 5년으로",
         "R3 drop FOMC +-3 days" = "R3 FOMC ±3일 제외", "R4 2010-2019" = "R4 2010\u{2013}2019 (trend 없음)",
         "R4 2020-2026" = "R4 2020\u{2013}2026 (trend 없음)", "R5 winsorized 1%" = "R5 1% 윈저화",
         "R6 5-day average conditions" = "R6 조건 5일 평균", "R7 signed gap, fx_vol" = "R7 부호 있는 gap, VIX 대신 환율 변동성",
         "R8 st_spread for H2" = "R8 H2 조건을 st_spread로", "R9 sample from 2012-05-31" = "R9 2012-05-31 이후",
         "R10 add s x |s|" = "R10 s × |s| 추가", "R11 within-year (s x year)" = "R11 연도 내 (s × 연도, trend 없음)")
  out <- m[x]; z <- grepl("^R12", x)
  out[z] <- sub("R12 fut3 z-window (\\d+) days, spec (.)", "R12 fut3 z 창 \\1일, 설정 \\2", x[z]); unname(out) }
pc <- function(p, h) ifelse(is.na(p), "\u{2013}", ifelse(is.na(h), fp(p), paste0(fp(p), " (", bold_if(fp(h), h < 0.05), ")")))
body6 <- sapply(seq_len(nrow(t6)), function(i) with(t6[i, ], tr(c(chk_ko(check),
  f(vix_est), pc(vix_p, vix_holm), f(fut3p_est), pc(fut3p_p, fut3p_holm), f(fut3sym_est), pc(fut3sym_p, NA)),
  cls = if (i == 1) "main" else NULL)))
T6 <- tbl(c(th_span(c("", "P3: s × log VIX", "P2: s\u{207A} × fut3", "참고: s × fut3 (대칭)"), c(1, 2, 2, 2)),
            tr(c("설정 (10년물)", "계수", "p (Holm)", "계수", "p (Holm)", "계수", "p"), "th")),
  body6, "표 8. 강건성: 10년물의 두 조건 효과",
  paste0("괄호 안 Holm p는 해당 설정의 1부 6개 검정 묶음 기준이며, 1부 설정과 R12에만 있다. R1\u{2013}R9는 fut3를 대칭(s × fut3)으로 넣은 식이라 s\u{207A} 항이 없다. ",
         "R1의 미 2년 충격은 10년물에 짧은 만기 충격을 넣은 것이다. 3년물은 Holm을 적용한 설정(1부, R12)에서 통과하는 조건 효과가 없다. 보정 없는 강건성 식에서는 2010\u{2013}2019년의 s × fut3(\u{2212}0.091, p < 0.001)이 유일하게 강하다.",
         src("paper_table6.csv")))

# ---- figure 1: timing diagram (SVG) ---------------------------------------------------
# Panel (a) a normal day, panel (b) the real holiday case stored by 02_analysis.R
# (res$alignment_case, checked there with stopifnot).
ac <- res$alignment_case
us_days <- seq(ac$date, ac$date1 - 1, by = "day")
us_days <- us_days[!format(us_days, "%u") %in% c("6", "7")]          # US weekdays t <= d < t+1
stopifnot(length(us_days) == ac$n_us)
kr_gap <- seq(ac$date + 1, ac$date1 - 1, by = "day"); kr_gap <- kr_gap[!format(kr_gap, "%u") %in% c("6", "7")]
wd <- function(d) c("월", "화", "수", "목", "금", "토", "일")[as.integer(format(d, "%u"))]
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
  tx(20, 26, "(a) 보통의 하루", 17, 700, INK, "start"),
  tx(40, 62, "통제: 전날 변화 Δy(t), 더미 D(t)", 16, 700, INK, "start"),
  tx(40, 85, "한국 t일 마감 때 알려진 값", 15, 400, MUTE, "start"),
  ln(250, 94, 250, 122, MUTE, 1.2, "4 3"),
  tx(620, 62, "충격 s(t) = 미국 금리 변화 (bp)", 16, 700),
  tx(620, 85, "한국 t일 마감 뒤 끝난 미국 거래일의 합", 15, 400, MUTE),
  ln(30, 184, 975, 184, INK, 1.5, arrow = TRUE),
  box2(40, 124, 210, KR, "#eef4fc", "한국 t일 마감", "종가 y(t)"),
  box2(400, 124, 280, US, "#fdf1eb", "미국 d일 장", "한국 시간으로 밤"),
  box2(760, 124, 200, KR, "#eef4fc", "한국 t+1일 마감", "종가 y(t+1)"),
  brk(145, 860, 192), tx(500, 234, "목표 Δy(t+1) = y(t+1) \u{2212} y(t) (bp)", 16, 700),
  # divider
  ln(20, 258, 980, 258, "#d9d8d2", 1),
  # panel (b)
  tx(20, 292, paste0("(b) 한국 휴장이 낀 실제 사례: ", format(ac$date, "%Y"), "년 ", md(ac$date), " → ", md(ac$date1)), 17, 700, INK, "start"),
  tx(540, 326, paste0("s(t) = 미 2년 금리 ", md(max(us_days)), " 종가 \u{2212} ", md(min(us_days) - 1), " 종가 = ", sg(ac$s_us2y), "bp"), 16, 700),
  tx(540, 350, paste0("미국 거래일 ", nb, "개 변화의 합. 한국은 ",
                      if (length(kr_gap)) paste0(md(min(kr_gap)), "\u{2013}", md(max(kr_gap)), " 휴장") else "휴장 없음", " (휴장 더미 = 1)"), 15, 400, MUTE),
  brk(ux0, ux0 + 420, 372, up = TRUE),
  ln(30, 436, 975, 436, INK, 1.5, arrow = TRUE),
  box2(40, 376, 210, KR, "#eef4fc", paste0("한국 ", md(ac$date), "(", wd(ac$date), ")"), "종가"),
  paste0(sapply(seq_len(nb), function(i) { x <- ux0 + (i - 1) * (uw + 16)
    box2(x, 376, uw, US, "#fdf1eb", paste0(md(us_days[i]), "(", wd(us_days[i]), ")"), "미국 장") }), collapse = ""),
  box2(790, 376, 170, KR, "#eef4fc", paste0("한국 ", md(ac$date1), "(", wd(ac$date1), ")"), "종가"),
  brk(145, 875, 444), tx(510, 488, paste0("Δy(t+1) 국고채 3년 = ", sg(ac$dy_kr3y), "bp (", md(ac$date), " 종가 → ", md(ac$date1), " 종가)"), 16, 700),
  "</svg>")
FIG1_SVG <- "output/figures/paper_figure1_timing.svg"
writeLines(svg1, FIG1_SVG, useBytes = TRUE)
F1 <- paste0("<figure class='fig'><figcaption>그림 1. 자료의 시점 정렬</figcaption>",
             "<img src='../figures/paper_figure1_timing.svg'><p class='note'>",
             "미국 금리는 뉴욕 오후 3시 30분 무렵 값이어서, (a)의 미국 장 변화 중 아시아 시간대 앞부분은 한국 t일 장중과 겹친다(3.2절). ",
             "미국 휴장일은 그날 변화가 0으로 들어가고, 자료가 없는 날의 값은 메워 넣지 않는다. (b)는 표본에 실제로 있는 연휴 구간의 정렬 사례다. 부록 B의 조건 변수도 한국 t일 마감 때 알려진 값만 사용한다.", src("paper_figure1_timing.svg (05_paper_tables.R가 생성)"), data_src(SRC_RATES), "</p></figure>")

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
  tx(X0, 30, "전이 계수", 15, 400, MUTE, "start"),
  tx((X0 + X1) / 2, Y1 + 46, "창의 끝 날짜", 15, 400, MUTE),
  full_of("k3"), full_of("k10"), path_of("k3"), path_of("k10"),
  ln(500, 22, 536, 22, KR, 2.4), tx(544, 28, "3년물 (← 미 2년)", 16, 700, KR, "start"),
  ln(740, 22, 776, 22, US, 2.4), tx(784, 28, "10년물 (← 미 10년)", 16, 700, US, "start"),
  "</svg>")
FIG2_SVG <- "output/figures/paper_figure2_rolling.svg"
writeLines(svg2, FIG2_SVG, useBytes = TRUE)
F2 <- paste0("<figure class='fig'><figcaption>그림 2. 250일 롤링 전이 계수</figcaption>",
             "<img src='../figures/paper_figure2_rolling.svg'><p class='note'>",
             "각 날짜의 값은 그날까지 250거래일 창에서 Δy(t+1)를 s(t)에 단순 회귀한 계수로, 식 (1)의 Δy(t)와 더미를 넣지 않아 수준이 식 (1)의 β와 조금 다를 수 있다. 점선은 식 (1)의 전체 표본 β(3년물 0.29, 10년물 0.30)다.",
             src("res$rolling_beta (figure5_rolling_beta.png와 같은 계열)"), "</p></figure>")

# ---- appendix tables A1-A5 ------------------------------------------------------------------
# A1 unit roots
ur <- res$unit_root
ur <- ur[ur$series %in% c("kr3y (level)", "kr10y (level)", "us2y (level)", "us10y (level)", "dy_kr3y", "dy_kr10y",
                        "s_us2y", "s_us10y", "abs_kr1y_gap", "fut3_cum", "vix"), ]   # main text + appendix B conditions (11-29 trim)
used_ko <- function(x, s) ifelse(grepl("(level)", s, fixed = TRUE), "차분", ifelse(x == "level", "수준", ifelse(x == "250-day rolling z", "250일 z", "그대로")))
ser_ko <- c("kr3y (level)" = "국고채 3년 금리 (수준)", "kr10y (level)" = "국고채 10년 금리 (수준)",
            "us2y (level)" = "미국 2년 금리 (수준)", "us10y (level)" = "미국 10년 금리 (수준)",
            dy_kr3y = "국고채 3년 일별 변화 Δy", dy_kr10y = "국고채 10년 일별 변화 Δy",
            s_us2y = "미국 2년 충격 s", s_us10y = "미국 10년 충격 s", abs_kr1y_gap = "G: |국고채 1년 \u{2212} 기준금리|",
            fut3_cum = "F: 외국인 3년 선물 누적 순매수", vix = "V: log VIX")
TA1 <- tbl(tr(c("계열", "N", "ADF τ", "5% 임계값", "KPSS", "KPSS p", "I(1) 판정", "분석에 사용한 형태"), "th"),
  sapply(seq_len(nrow(ur)), function(i) with(ur[i, ], tr(c(ser_ko[[series]], format(n, big.mark = ","), f(adf_tau, 2), f(adf_cv5, 2), f(kpss, 3),
    fp(kpss_p), ifelse(I1, "예", "아니오"), used_ko(used_as, series))))),
  "표 A1. 단위근 검정",
  paste0("ADF는 상수항과 AIC 시차, KPSS는 수준 정상성 귀무가설. I(1) 판정 = ADF가 단위근을 기각하지 못하고 KPSS가 정상성을 기각한 경우(사전 규칙). ",
         "금리 수준은 I(1)이라 분석에는 차분(Δy, s)을 사용한다. 국고채 변화의 KPSS는 5%에서 경계적으로 기각하지만 1%에서는 기각하지 못한다(3.1절). 부록 B의 세 조건(G, F, V)은 수준 그대로다. KPSS p는 표 보간값이라 0.01\u{2013}0.10에서 잘린다.", src("appendixA_unit_root.csv")))
# A2 diagnostics
dg <- res$diagnostics
TA2 <- tbl(c(th_span(c("", "Ljung\u{2013}Box Q(10)", "ARCH LM(5)", "VIF (설정 A 식)"), c(1, 2, 2, 3)),
             tr(c("목표", "Q", "p", "LM", "p", "|kr1y_gap|", "fut3", "log VIX"), "th")),
  sapply(seq_len(nrow(dg)), function(i) with(dg[i, ], tr(c(tg_ko[target], f(ljung_box_q10, 2), fp(lb_p), f(arch_lm5, 1), fp(arch_p),
    f(vif_H1, 2), f(vif_H2, 2), f(vif_H3, 2))))),
  "참고 표 R1. 잔차 진단 (설정 A, 본문 제외)",
  paste0("잔차에 남은 자기상관은 없지만(Ljung\u{2013}Box) 조건부 이분산은 강하다(ARCH LM). 그래서 표준오차는 HAC로 구하고 변동성은 GARCH-X로 따로 본다. ",
         "VIF는 세 조건 사이의 공선성 지표다.", src("diagnostics.csv")))
# A3 R2 decomposition (10-year, no trend, no mon)
rb2 <- res$robustness[grepl("^R2", res$robustness$check) & res$robustness$target == "k10", ]
r2g <- function(tp, term, col) pick_v(rb2[rb2$check == paste0("R2 split by tp_", tp) & rb2$term == term, col])
pick_v <- function(v) if (length(v)) v[1] else NA
terms_a3 <- c("s_exp", "s_tp", "s_exp:vix", "s_tp:vix", "s_exp:fut3_cum", "s_tp:fut3_cum", "s_exp:abs_kr1y_gap", "s_tp:abs_kr1y_gap")
lab_a3 <- c("s_exp (기대 부분)", "s_tp (기간 프리미엄 부분)", "s_exp × log VIX", "s_tp × log VIX", "s_exp × fut3", "s_tp × fut3",
            "s_exp × |kr1y_gap|", "s_tp × |kr1y_gap|")
TA3 <- tbl(c(th_span(c("", "ACM 분해", "KW 분해"), c(1, 2, 2)), tr(c("항 (10년물)", "계수", "p", "계수", "p"), "th")),
  sapply(seq_along(terms_a3), function(i) tr(c(lab_a3[i], f(r2g("acm", terms_a3[i], "est")), fp(r2g("acm", terms_a3[i], "p")),
                                            f(r2g("kw", terms_a3[i], "est")), fp(r2g("kw", terms_a3[i], "p"))))),
  "표 A2. 미국 10년물 충격의 기대·기간 프리미엄 분해 (사후 점검, 5.3절)",
  paste0("s_tp = 미국 10년물 기간 프리미엄 변화(ACM: Adrian, Crump and Moench 2013; KW: Kim and Wright 2005), s_exp = s \u{2212} s_tp. ",
         "식 (4)에서 s를 두 부분으로 나눈 것(추세·mon 없음). 보정 없이 보고한다.", src("table6_robustness.csv (R2 행)")))
# A4 out-of-sample, all comparisons
t5o <- res$table5
cmp_ko <- c("M1 vs M0" = "M1 vs M0 (상수 예측)", "M2 vs M1" = "M2 vs M1", "M4 vs M1 (N5)" = "M4 vs M1 (N5)",
            "M4 vs M2 (N7, non-nested)" = "M4 vs M2 (N7, 비중첩)", "M3 vs M1" = "M3 vs M1 (LASSO)", "M3 vs M2 (non-nested)" = "M3 vs M2 (비중첩)")
TA4 <- tbl(tr(c("목표", "비교", "N", "R²_OOS", "Clark\u{2013}West p", "GW 무조건부 p", "수업 gwtest p"), "th"),
  sapply(seq_len(nrow(t5o)), function(i) with(t5o[i, ], tr(c(tg_short_ko[target], cmp_ko[comparison], format(n, big.mark = ","),
    paste0(f(100 * r2_oos, 2), "%"), fp(cw_p), fp(p_uncond), fp(gw_course_p))))),
  "참고 표 R2. 표본외 예측 비교 전체 (2014-01-10 ~ 2026-10, 1,000일 롤링, 본문 제외)",
  paste0("R²_OOS = 1 \u{2212} MSFE(앞 모형)/MSFE(뒤 모형). Clark\u{2013}West는 중첩 비교에만 쓰며 단측이다. GW 무조건부 p는 양측(본문 N7은 같은 통계량의 단측). ",
         "M0 = 상수, M3 = 롤링 LASSO(BIC, 20일마다 재추정; 후보 8개 조건과 상호작용). 전체 표본 LASSO와 Elastic Net은 두 만기 모두 상호작용 후보 8개 중 하나도 고르지 않는다(table4_lasso.csv). ",
         "수업 gwtest p는 수업 코드 gw.test(τ = 1)의 결과로, 절대 오차 손실의 무조건부 검정(양측)이다.", src("table5_oos.csv")))
# A5 Holm over all 14 tests
h14 <- res$part3$holm14
lab14 <- function(x) { mat <- ifelse(grepl(" k3$", x), " · 3년물", " · 10년물"); x <- sub(" k(3|10)$", "", x)
  h <- c(H1 = "P1 기대", H2 = "P2 수급 (s\u{207A})", H3 = "P3 위험")
  ifelse(grepl("^P1 spec A ", x), paste0("1부 설정 A ", h[sub("^P1 spec A ", "", x)]), paste0("3부 ", test_ko[substr(x, 1, 2)])) |> paste0(mat) }
TA5 <- tbl(tr(c("검정", "p", "14개 Holm p"), "th"),
  sapply(seq_len(nrow(h14)), function(i) with(h14[i, ], tr(c(lab14(test), fp(p), bold_if(fp(p_holm_14), p_holm_14 < 0.05))))),
  "참고 표 R3. 1부(설정 A) 6개와 3부 8개를 합친 14개 Holm 보정 (본문 제외)",
  paste0("본문 판정은 묶음별(1부 6개, 3부 8개) 보정을 따른다. 이 표는 두 묶음을 합쳐도 결론이 같은지 보이는 각주용이다. 굵게 = 14개 Holm p < 0.05.",
         src("table8c_holm14_footnote.csv")))

# A6 exogeneity (Granger) check
gr <- res$granger
TA6 <- tbl(c(th_span(c("", "", "미국 식: s(t) ← 국고채 시차", "식 (1)의 β"), c(1, 2, 4, 2)),
             tr(c("목표", "시차 p", "N", "국고채 시차 계수 합", "Wald χ²(p)", "p", "ΔR² (%p)", "기준", "+ 국고채 시차"), "th")),
  sapply(seq_len(nrow(gr)), function(i) with(gr[i, ], tr(c(tg_ko[target], lags, format(n, big.mark = ","), f(sum_kr), f(W, 2),
    bold_if(fp(p), p < 0.05), f(100 * dR2, 2), f(beta0_base), f(beta0_with_lags))))),
  "표 A3. 미국 충격의 외생성 점검 (Granger 검정)",
  paste0("s(t)를 자기 시차 p개와 국고채 변화 Δy(t\u{2212}1), …, Δy(t\u{2212}p)에 회귀하고 국고채 시차 계수가 모두 0인지 HAC Wald로 검정한다. ",
         "Δy(t)는 s(t)와 시간이 겹쳐 넣지 않는다. ΔR²는 국고채 시차를 더했을 때 늘어난 R². 오른쪽 두 열은 같은 시차를 식 (1)에 넣기 전과 후의 β. 굵게 = p < 0.05.",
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
T7 <- tbl(c(th_span(c("", "3년물", "10년물"), c(1, 4, 4)),
            tr(c("(a) 미리 정한 검정 (Holm 8개)", "효과", "통계량", "p", "Holm p", "효과", "통계량", "p", "Holm p"), "th")),
  c(test_row("V1", "V1 d(log VIX) > 0 (LR, χ\u{0304}²)", function(x) f(x, 3)),
    test_row("V2", "V2 c_hi = c_lo (LR, 양측)", function(x) f(x, 3)),
    test_row("V3", "V3 G1 vs G0: 미국 충격 (QLIKE, DMW)", pctf),
    test_row("V4", "V4 G2 vs G1: + log VIX (QLIKE, DMW)", pctf),
    tr(c("<b>(b) GARCH-X 추정 (Student t)</b>", rep("", 8)), cls = "sec")),
  "표 7. 변동성 전이: GARCH-X와 변동성 예측 (설계 v7)",
  paste0("분산식 h(t+1) = ω + α ε(t)² + β h(t) + c·s(t)²/100 + d·log VIX(t). V1은 d = 0을 c만 있는 GARCH-X와 비교하는 우도비 검정이며 d ≥ 0 제약 때문에 χ\u{0304}²(50:50)를 쓴다. ",
         "V2는 c를 VIX가 중앙값보다 높은 날(c_hi)과 낮은 날(c_lo)로 나눈다(평균식에 HV, s × HV 포함). 효과 = c_hi \u{2212} c_lo. ",
         "V3·V4는 1,000일 롤링 창(20일마다 재추정)의 1일 앞 분산 예측 3,140개를 M1 예측오차 제곱(하한 0.01)에 대해 QLIKE로 비교한 DMW 단측 검정이다. 효과 = 상대 QLIKE 개선(양수 = 큰 모형이 나음). ",
         "설계는 결과 전에 커밋했다(docs/조건별전이_4부_변동성설계.md). 굵게 = Holm p < 0.05."))
# GARCH-X coefficient panel appended as extra rows
T7 <- sub("</table>", paste0(
  row7("α (ARCH)", "V1: c + d logVIX", "alpha1"), row7("β (GARCH)", "V1: c + d logVIX", "beta1"),
  row7("c (미국 충격² / 100)", "V1: c + d logVIX", "vxreg1"), row7("d (log VIX)", "V1: c + d logVIX", "vxreg2"),
  "</table>"), T7, fixed = TRUE)
T7 <- gsub("<tr class='sec'><td><b>\\(b\\)[^<]*</b></td>(<td></td>){8}</tr>",
           "<tr class='sec'><td colspan='9'><b>(b) V1 모형의 분산식 계수 (괄호: robust 표준오차)</b></td></tr>", T7)

vr <- P4$var
var_row <- function(m) { cells <- m
  for (tg in names(tg_ko)) for (q in c(0.01, 0.05)) { r <- vr[vr$target == tg & vr$level == q & vr$model == m, ]
    cells <- c(cells, paste0(f(100 * r$rate, 2), "%"), fp(r$kupiec_p)) }
  tr(cells) }
model_ko <- c(RiskMetrics = "RiskMetrics (λ = 0.94)", G0 = "G0 GARCH-t", G1 = "G1 + 미국 충격", G2 = "G2 + 미국 충격 + log VIX")
T8 <- tbl(c(th_span(c("", "3년물", "10년물"), c(1, 4, 4)),
            th_span(c("", "1% VaR", "5% VaR", "1% VaR", "5% VaR"), c(1, 2, 2, 2, 2)),
            tr(c("모형", "위반율", "Kupiec p", "위반율", "Kupiec p", "위반율", "Kupiec p", "위반율", "Kupiec p"), "th")),
  sapply(names(model_ko), function(m) sub(paste0("<td>", m, "</td>"), paste0("<td>", model_ko[m], "</td>"), var_row(m), fixed = TRUE)),
  "표 8. 국고채 금리 상승 위험의 1일 VaR (서술적 분석)",
  paste0("국고채 금리 상승(채권 가격 하락)을 손실로 본 위쪽 꼬리 VaR. 표 7과 같은 롤링 예측 3,140일. 위반율의 기대값은 1%와 5%이고, Kupiec 검정은 위반율이 기대값과 같은지를 본다(p가 작으면 VaR가 틀림). ",
         "RiskMetrics는 M1 예측오차의 EWMA 분산과 정규 분위수, G 모형은 Student t 분위수를 쓴다. 보정 없는 서술적 분석이다."))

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
  tx((ax_a$x0 + ax_a$x1) / 2, ax_a$y1 + 46, "h (한국 거래일)", 15, 400, MUTE),
  tx(ax_a$x0, 24, "(a) 10년물: h일 누적 전이 β_h", 17, 700, INK, "start"),
  pline(pxa(mh$h), pya(mh$beta_monetary), US, 2.4), pline(pxa(mh$h), pya(mh$beta_growth), KR, 2.4), pline(pxa(mh$h), pya(mh$beta), GRY, 1.6, "5 4"),
  tx(pxa(10) - 4, pya(mh$beta_monetary[10]) - 10, "통화정책형", 15, 700, US, "end"),
  tx(pxa(10) - 4, pya(mh$beta_growth[10]) + 22, "성장형", 15, 700, KR, "end"),
  tx(pxa(1) + 4, pya(mh$beta[1]) + 24, "전체", 15, 400, GRY, "start"),
  paste0(sapply(seq(0, ax_b$ymax, 0.1), function(v) paste0(ln(ax_b$x0, pyb(v), ax_b$x1, pyb(v), if (v == 0) GRY else "#e4e3dd", 1),
    tx(ax_b$x0 - 8, pyb(v) + 5, paste0(round(100 * v), "%"), 15, 400, MUTE, "end"))), collapse = ""),
  paste0(sapply(seq(2014, 2026, 4), function(y) { x <- pxb(as.Date(paste0(y, "-01-01"))); paste0(ln(x, ax_b$y1, x, ax_b$y1 + 5, MUTE, 1), tx(x, ax_b$y1 + 24, y, 15, 400, MUTE)) }), collapse = ""),
  tx((ax_b$x0 + ax_b$x1) / 2, ax_b$y1 + 46, "창의 끝 날짜", 15, 400, MUTE),
  tx(ax_b$x0, 24, "(b) 국고채 예측오차 분산 중 미국 충격 비율", 17, 700, INK, "start"),
  pline(pxb(rf$end_date), pyb(rf$us_share_kr3), KR, 1.8), pline(pxb(rf$end_date), pyb(rf$us_share_kr10), US, 1.8),
  ln(ax_b$x0 + 10, ax_b$y0 + 6, ax_b$x0 + 40, ax_b$y0 + 6, KR, 2.4), tx(ax_b$x0 + 46, ax_b$y0 + 11, "3년물", 15, 700, KR, "start"),
  ln(ax_b$x0 + 110, ax_b$y0 + 6, ax_b$x0 + 140, ax_b$y0 + 6, US, 2.4), tx(ax_b$x0 + 146, ax_b$y0 + 11, "10년물", 15, 700, US, "start"),
  "</svg>")
# (old figure 3 of design v7 is no longer written to disk; the paper figure 3 is paper_figure3_us_share.svg)
F3 <- paste0("<figure class='fig'><figcaption>그림 3. 전이는 며칠 유지되는가, 시기에 따라 얼마인가</figcaption>",
             "<img src='../figures/paper_figure3_horizon_fevd.svg'><p class='note'>",
             "(a) y(t+h) \u{2212} y(t)를 s(t)에 회귀한 직접 다단계 계수(HAC 시차 max(9, h)). 통화정책형·성장형은 s × mon을 넣은 같은 식. ",
             "(b) 4변수 VAR[미 2년, 미 10년, 국고 3년, 국고 10년](시차 ", P4$var_model$lag_bic, ", BIC)을 1,000일 창으로 20일마다 추정해 구한 10일 예측오차 분산분해에서 미국 두 충격의 비율. Cholesky 순서는 시간 순서(미국 → 한국)다.",
             src("res$part4$multi_horizon, res$part4$var_model$rolling_fevd"), "</p></figure>")

# appendix A7: supplementary GARCH-X checks, diagnostics, VAR Granger, cointegration
sp <- P4$supp; dg <- P4$diag; co <- P4$coint; gv <- P4$var_model$granger
chk_ko4 <- c("US up vs down shock: c+ = c-" = "미 금리 상승 vs 하락 충격: c\u{207A} = c\u{207B}",
             "P1 split: c(G high) = c(G low)" = "P1 분할: c(G 높음) = c(G 낮음)",
             "P2 split: c+(F high) = c+(F low)" = "P2 분할: c\u{207A}(F 높음) = c\u{207A}(F 낮음)",
             "V1 under gjrGARCH: d > 0 (chi-bar)" = "V1을 gjrGARCH로: d > 0 (χ\u{0304}²)")
TA7 <- tbl(c(th_span(c("", "3년물", "10년물"), c(1, 3, 3)), tr(c("보조 점검 (보정 없음)", "a", "b", "p", "a", "b", "p"), "th")),
  c(sapply(names(chk_ko4), function(k) { cells <- chk_ko4[k]
      for (tg in names(tg_ko)) { r <- sp[sp$check == k & sp$target == tg, ]; cells <- c(cells, f(r$a, 3), f(r$b, 3), bold_if(fp(r$p), r$p < 0.05)) }
      tr(cells) }),
    tr(c("표준화 잔차 Ljung\u{2013}Box(10) p: z / z² (V1 모형)", "", fp(dg$lb_z[dg$target == "k3" & dg$model == "V1"]), fp(dg$lb_z2[dg$target == "k3" & dg$model == "V1"]),
         "", fp(dg$lb_z[dg$target == "k10" & dg$model == "V1"]), fp(dg$lb_z2[dg$target == "k10" & dg$model == "V1"])), cls = "sec"),
    tr(c("공적분: Phillips\u{2013}Ouliaris Pz (5% 임계값)", f(co$po_stat[2], 2), f(co$po_cv5[2], 2), ifelse(co$po_reject[2], "기각", "유지"),
         f(co$po_stat[1], 2), f(co$po_cv5[1], 2), ifelse(co$po_reject[1], "기각", "유지"))),
    tr(c("공적분: Johansen trace r = 0 (5% 임계값)", f(co$jo_r0[2], 2), f(co$jo_r0_cv5[2], 2), ifelse(co$jo_reject_r0[2], "기각", "유지"),
         f(co$jo_r0[1], 2), f(co$jo_r0_cv5[1], 2), ifelse(co$jo_reject_r0[1], "기각", "유지"))),
    paste0("<tr class='sec'><td colspan='7'>VAR Granger (두 만기 함께): 미국 → 국고채 F ", f(gv$F[gv$cause == "US -> KTB"], 2), ", p ", fp(gv$p[gv$cause == "US -> KTB"]),
           " · 국고채 → 미국 F ", f(gv$F[gv$cause == "KTB -> US"], 2), ", p ", ifelse(gv$p[gv$cause == "KTB -> US"] < 1e-10, "< 1e-10", fp(gv$p[gv$cause == "KTB -> US"])), "</td></tr>")),
  "표 A4. 4부 보조 점검: GARCH-X 변형, 진단, 공적분, VAR",
  paste0("a, b: 상승·하락 행은 c\u{207A}, c\u{207B}; 분할 행은 조건이 높은 날과 낮은 날의 c; gjrGARCH 행은 d와 비대칭 계수 γ. 공적분 행의 a = 통계량, b = 5% 임계값, p 열 = 귀무가설(공적분 없음)의 기각 여부. ",
         "공적분 짝은 국고 3년\u{2013}미 2년, 국고 10년\u{2013}미 10년 수준(한국 t일 종가, 그 전 마지막 미국 종가). ",
         "VAR Granger의 국고채 → 미국 방향은 한 행의 국고채 시차 Δy(t)가 s(t)의 앞부분과 시간이 겹치는 기계적 관계를 포함한다(3.2절, 표 A3은 이를 빼고 검정)."))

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
TD <- tbl(c(tr(c("(a) 기간별 추정", "기간", "N", "β", "σ_s (bp)", "σ_e (bp)", "분산 비율", "로짓", "미국 의존도(VAR)", "미국 의존도(GARCH)"), "th")),
  c(per_row("k3", 1), per_row("k3", 2), per_row("k10", 1), per_row("k10", 2),
    tr(c("<b>(b) 분해와 검정</b>", "3년물 값", "95% 구간", "p", "Holm p", "10년물 값", "95% 구간", "p", "Holm p", ""), cls = "sec"),
    l_row("L1", "L1 미국 의존도 증가 (확인)"), l_row("L2", "L2 충격 확대 C_s"), l_row("L3", "L3 전이 강화 C_β"),
    l_row("L4", "L4 한국 고유 변동 C_e"), l_row("L5", "L5 C_s \u{2212} C_β")),
  "표 3. 높아진 미국 의존도: 세 가지 측정과 분해",
  paste0("(a) 식 (1)을 기간마다 추정. σ_s = 미국 충격 표준편차, σ_e = 잔차 표준편차, 분산 비율 = β²σ²_s / (β²σ²_s + σ²_e). ",
         "미국 의존도(VAR) = 4변수 VAR(시차 1, Cholesky 미국 → 한국) 10일 예측오차 분산분해에서 미국 두 충격의 비율. ",
         "미국 의존도(GARCH) = 미국 충격과, 식 (1)에서 β와 상수항을 연도마다 둔 회귀 잔차의 GARCH(1,1)-t 조건부 분산을 연도별 β와 결합한 날마다의 분산 비율의 기간 평균(측정 방식은 추정 전에 정했고 기간 평균은 분해 결과를 본 뒤 계산한 서술적 측정, 검정 없음). ",
         "(b) 식 (3)의 로짓 분해: C_s = Δlog σ²_s, C_β = 2Δlog|β|, C_e = \u{2212}Δlog σ²_e (2020년대 \u{2212} 2010년대). C_e < 0은 한국 고유 변동이 커져 미국 의존도를 줄였다는 뜻이다. L1은 %p, L2\u{2013}L5는 로짓 단위다. 이동 블록 부트스트랩(20일, 1,999회) 95% 백분위 구간과 귀무가설로 옮긴 분포의 p. ",
         "L2·L5는 단측, L3·L4는 양측. Holm은 L2\u{2013}L5 × 만기 2 = 8개에 적용(굵게 = Holm p < 0.05). L1은 가설을 정할 때 이미 알려진 방향(1절)의 확인이라 보정에서 뺀다.",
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
  tx((ax_c$x0 + ax_c$x1) / 2, ax_c$y1 + 46, "1,000일 창의 끝 날짜", 15, 400, MUTE), ytx(16, (ax_c$y0 + ax_c$y1) / 2, "미국 의존도"),
  tx(ax_c$x0, 24, "(a) VAR 분산분해의 미국 의존도 (롤링)", 17, 700, INK, "start"),
  pline(pxc(rf$end_date), pyc(rf$us_share_kr3), KR, 1.8), pline(pxc(rf$end_date), pyc(rf$us_share_kr10), US, 1.8),
  ln(ax_c$x0 + 10, ax_c$y0 + 6, ax_c$x0 + 40, ax_c$y0 + 6, KR, 2.4), tx(ax_c$x0 + 46, ax_c$y0 + 11, "3년물", 15, 700, KR, "start"),
  ln(ax_c$x0 + 110, ax_c$y0 + 6, ax_c$x0 + 140, ax_c$y0 + 6, US, 2.4), tx(ax_c$x0 + 146, ax_c$y0 + 11, "10년물", 15, 700, US, "start"),
  paste0(sapply(seq(ax_d$ymin, ax_d$ymax, 0.5), function(v) paste0(ln(ax_d$x0, pyd(v), ax_d$x1, pyd(v), if (v == 0) GRY else "#e4e3dd", 1),
    tx(ax_d$x0 - 8, pyd(v) + 5, formatC(v, format = "f", digits = 1), 15, 400, MUTE, "end"))), collapse = ""),
  paste0(sapply(seq(2011, 2026, 3), function(y) tx(pxd(y), ax_d$y1 + 24, y, 15, 400, MUTE)), collapse = ""),
  tx((ax_d$x0 + ax_d$x1) / 2, ax_d$y1 + 46, "연도", 15, 400, MUTE), ytx(ax_d$x0 - 54, (ax_d$y0 + ax_d$y1) / 2, "2011\u{2013}2026년 평균 대비 로그 차이"),
  tx(ax_d$x0, 24, "(b) 10년물 연도별 분해", 17, 700, INK, "start"),
  pline(pxd(cy$year), pyd(cy$c_s), US, 2.2), pline(pxd(cy$year), pyd(cy$c_beta), KR, 2.2), pline(pxd(cy$year), pyd(cy$c_e), GRN, 2.2, "6 4"),
  ln(ax_d$x0 + 10, ax_d$y0 + 6, ax_d$x0 + 40, ax_d$y0 + 6, US, 2.4), tx(ax_d$x0 + 46, ax_d$y0 + 11, "충격 크기", 15, 700, US, "start"),
  ln(ax_d$x0 + 135, ax_d$y0 + 6, ax_d$x0 + 165, ax_d$y0 + 6, KR, 2.4), tx(ax_d$x0 + 171, ax_d$y0 + 11, "전이 계수", 15, 700, KR, "start"),
  ln(ax_d$x0 + 260, ax_d$y0 + 6, ax_d$x0 + 290, ax_d$y0 + 6, GRN, 2.4, "6 4"), tx(ax_d$x0 + 296, ax_d$y0 + 11, "한국 고유 변동", 15, 700, GRN, "start"),
  "</svg>")
TD <- sub("<figure class='tbl'>", "<figure class='tbl tight'>", TD, fixed = TRUE)
FIGD_SVG <- "output/figures/paper_figure3_us_share.svg"
writeLines(svgD, FIGD_SVG, useBytes = TRUE)
FD <- paste0("<figure class='fig'><figcaption>그림 3. 높아진 미국 의존도와 그 구성</figcaption>",
             "<img src='../figures/paper_figure3_us_share.svg'><p class='note'>",
             "(a) 4변수 VAR(시차 ", P4$var_model$lag_bic, ")를 1,000일 창으로 20일마다 추정한 10일 예측오차 분산분해에서 미국 두 충격의 비율. ",
             "(b) 미국 충격과 식 (1) 잔차의 GARCH(1,1)-t 조건부 분산의 연평균과 연도별 전이 계수로 구한 세 요인: 충격 크기 = log(연평균 σ²_s(t) / 2011\u{2013}2026년 평균), 전이 계수 = 2 log(|β_연도| / 2011\u{2013}2026년 기하평균), 한국 고유 변동 = \u{2212}log(연평균 σ²_e(t) / 2011\u{2013}2026년 평균). ",
             "세 값의 합은 그해 분산 비율 로짓이 2011\u{2013}2026년 평균 수준에서 떨어진 정도다(한국 고유 변동이 커지면 음수). 2010년은 10년물 전이 계수가 0에 가까워(0.02) 그림과 기준 평균에서 모두 뺐다. ±1.5에서 잘랐다.",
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
TM <- tbl(c(th_span(c("", "3년물 (← 미 2년)", "10년물 (← 미 10년)"), c(1, 4, 4)),
            tr(c("", "2010\u{2013}19", "2020\u{2013}26", "차이 [95% 구간]", "p (Holm p)", "2010\u{2013}19", "2020\u{2013}26", "차이 [95% 구간]", "p (Holm p)"), "th")),
  c(m_row("다음 날 반응 CIRF(1)", function(tg, k) cv6(tg, k, 1)),
    m_row("<b>M1</b> 10일 누적 CIRF(10)", function(tg, k) cv6(tg, k, 10), "M1"),
    m_row("<b>M2</b> 첫날 뒤 추가 반응 A = CIRF(10) \u{2212} CIRF(1)", function(tg, k) cv6(tg, k, 10) - cv6(tg, k, 1), "M2"),
    m_row("직접 다단계 회귀 10일 누적 (확인)", function(tg, k) dr6[dr6$target == tg & dr6$h == 10, if (k == "2010-2019") "b_early" else "b_late"], lp = TRUE)),
  "표 4. 기간별 누적 반응과 지속성 검정",
  paste0("4변수 VAR(시차 ", res$part4$var_model$lag_bic, ")를 기간마다 추정하고, 짝 미국 금리를 Cholesky 순서 맨 앞에 두어 그 금리가 첫날 1bp 움직이는 충격에 대한 국고채의 h일 누적 반응 CIRF(h)를 구한다. ",
         "M1은 단측, M2는 양측이며 이동 블록 부트스트랩(20일, 1,999회) 95% 백분위 구간과 귀무가설로 옮긴 분포의 p다. Holm은 M1\u{2013}M2 × 만기 2 = 4개(굵게 = Holm p < 0.05). ",
         "단위는 미국 1bp당 bp다. 마지막 행은 100·(y(t+h) \u{2212} y(t))를 식 (1)의 설명변수에 기간마다 회귀한 계수(HAC 시차 max(9, h), 기간 경계를 넘는 관측 제외)이며, z는 두 기간 차이, p는 단측이다.",
         src("res$part6$tests, $cirf, $direct")))
TM <- sub("<figure class='tbl'>", "<figure class='tbl tight'>", TM, fixed = TRUE)

W5 <- 1000; H5 <- 380
ax5 <- list(list(x0 = 70, x1 = 470, tg = "k3", ttl = "(a) 국고 3년 ← 미 2년"), list(x0 = 575, x1 = 975, tg = "k10", ttl = "(b) 국고 10년 ← 미 10년"))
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
    tx((a$x0 + a$x1) / 2, y51 + 46, "h (한국 거래일)", 15, 400, MUTE),
    tx(a$x0, 24, a$ttl, 17, 700, INK, "start"), if (a$tg == "k3") ytx(16, (y50 + y51) / 2, "누적 반응 (bp)") else "",
    band(a, dE, KR), band(a, dL, US),
    pline(px5(a, dE$h), py5(dE$cirf), KR, 2.4), pline(px5(a, dL$h), py5(dL$cirf), US, 2.4),
    dots(a, dd$h, dd$b_early, KR), dots(a, dd$h, dd$b_late, US)) }
svg5 <- paste0(
  "<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 ", W5, " ", H5, "' font-family=\"'Noto Serif KR','AppleMyungjo',serif\">",
  "<rect width='", W5, "' height='", H5, "' fill='#ffffff'/>", panel5(ax5[[1]]), panel5(ax5[[2]]),
  ln(ax5[[1]]$x0 + 10, y50 + 6, ax5[[1]]$x0 + 40, y50 + 6, KR, 2.4), tx(ax5[[1]]$x0 + 46, y50 + 11, "2010\u{2013}19", 15, 700, KR, "start"),
  ln(ax5[[1]]$x0 + 130, y50 + 6, ax5[[1]]$x0 + 160, y50 + 6, US, 2.4), tx(ax5[[1]]$x0 + 166, y50 + 11, "2020\u{2013}26", 15, 700, US, "start"),
  sprintf("<circle cx='%g' cy='%g' r='4' fill='#ffffff' stroke='%s' stroke-width='1.8'/>", ax5[[1]]$x0 + 265, y50 + 6, MUTE),
  tx(ax5[[1]]$x0 + 276, y50 + 11, "직접 다단계 회귀", 15, 400, MUTE, "start"),
  "</svg>")
FIGM_SVG <- "output/figures/paper_figure4_persistence.svg"
writeLines(svg5, FIGM_SVG, useBytes = TRUE)
FM <- paste0("<figure class='fig'><figcaption>그림 4. 미국 1bp 충격에 대한 국고채의 누적 반응, 기간별</figcaption>",
             "<img src='../figures/paper_figure4_persistence.svg'><p class='note'>",
             "선 = 기간별 VAR의 누적 반응 CIRF(h), 띠 = 각 기간 CIRF(h)의 블록 부트스트랩 90% 구간(5\u{2013}95% 분위), 점 = 같은 기간의 직접 다단계 회귀 계수. 단위는 미국 1bp당 bp. 표 4의 95% 구간은 두 기간의 차이에 대한 것이라 이 띠와 다르다.",
             src("res$part6$cirf, $direct"), "</p></figure>")

g_row <- function(i) { r <- gc6[i, ]
  tr(c(if (r$period == "2010-2019") tg_short_ko[r$target] else "", c("2010-2019" = "2010\u{2013}19", "2020-2026" = "2020\u{2013}26")[r$period],
       f(r$omega, 3), f(r$persistence, 3), paste0(f(r$c, 3), " <span class='se'>(", if (r$c < 1e-4) "\u{2013}" else f(r$se_c, 3), ")</span>"),   # no se at the boundary c = 0
       bold_if(fpb(r$lr_p), r$lr_p < 0.05), paste0(f(100 * r$VS, 1), "%"), f(r$E_h, 1), f(r$var_e_ols, 1))) }
TG <- tbl(tr(c("", "기간", "ω (bp²)", "a + b", "c (강건 표준오차)", "c = 0 LR p", "변동성 경로 몫 VS", "함의된 장기 평균 분산 E[σ²] (bp²)", "회귀 잔차 분산 (bp²)"), "th"),
  sapply(seq_len(nrow(gc6)), g_row),
  "표 5. 기간별 GARCH-X: 미국 충격이 국고채 변동성에 주는 영향",
  paste0("식 (5)를 기간마다 추정(평균식 = 식 (1), Student t). c는 다음 날 분산에 미국 충격² / 100이 더하는 크기이고, c ≥ 0 제약 때문에 LR 검정은 χ\u{0304}²(50:50)다(보정 없음, 굵게 = p < 0.05). 판정은 LR p로 하고, c = 0에 붙은 칸은 표준오차를 표시하지 않는다. ",
         "VS = c·E[x] / (ω + c·E[x])는 정상 GARCH-X의 장기 평균 분산 가운데 미국 충격이 변동성 경로로 만든 몫(변동성 경로 몫)이다. 함의된 E[σ²] = (ω + c·E[x]) / (1 \u{2212} a \u{2212} b)를 오른쪽 열의 회귀 잔차 분산(표 3 σe의 제곱)과 비교한다. 3년물 2020\u{2013}26의 VS는 E[σ²]가 회귀 잔차 분산의 두 배여서 불안정하다. ",
         "모든 적합이 수렴했고 표준화 잔차와 그 제곱의 Ljung\u{2013}Box(10) p ≥ 0.17.",
         src("res$part6$variance_channel")))
TG <- sub("<figure class='tbl'>", "<figure class='tbl tight'>", TG, fixed = TRUE)

# ---- appendix A3 (11-29): model diagnostics for the main text ------------------------------------
dgm <- res$diagnostics; gcx <- res$part6$variance_channel; vrt <- res$part6$var_roots; cox <- res$part4$coint
gcell <- function(tg, col) paste(f(gcx[[col]][gcx$target == tg & gcx$period == "2010-2019"], 3),
                                 f(gcx[[col]][gcx$target == tg & gcx$period == "2020-2026"], 3), sep = " / ")
gpz <- function(tg) paste(sapply(c("2010-2019", "2020-2026"), function(k) {
  r <- gcx[gcx$target == tg & gcx$period == k, ]; paste0(fp(r$lb_z), ", ", fp(r$lb_z2)) }), collapse = " / ")
cocell <- function(i, st, cv, rj) paste0(f(cox[[st]][i], 2), " (", f(cox[[cv]][i], 2), ", ", ifelse(cox[[rj]][i], "기각", "유지"), ")")
vr1 <- vrt[vrt$lag == 1, ]; vr2 <- vrt[vrt$lag == 2, ]
TDX <- tbl(tr(c("점검", "3년물", "10년물"), "th"),
  c(tr(c("식 (1) 잔차 Ljung\u{2013}Box Q(10) p", fp(dgm$eq1_lb_p[dgm$target == "k3"]), fp(dgm$eq1_lb_p[dgm$target == "k10"]))),
    tr(c("식 (1) 잔차 ARCH LM(5) 통계량 (p)", paste0(f(dgm$eq1_arch_lm5[dgm$target == "k3"], 1), " (", fp(dgm$eq1_arch_p[dgm$target == "k3"]), ")"),
         paste0(f(dgm$eq1_arch_lm5[dgm$target == "k10"], 1), " (", fp(dgm$eq1_arch_p[dgm$target == "k10"]), ")"))),
    tr(c("GARCH-X 표준화 잔차 Ljung\u{2013}Box(10) p: u, u² (2010년대 / 2020년대)", gpz("k3"), gpz("k10")), cls = "sec"),
    tr(c("GARCH-X 지속성 a + b (2010년대 / 2020년대)", gcell("k3", "persistence"), gcell("k10", "persistence"))),
    tr(c("공적분 Phillips\u{2013}Ouliaris Pz (5% 임계값, 판정)", cocell(2, "po_stat", "po_cv5", "po_reject"), cocell(1, "po_stat", "po_cv5", "po_reject")), cls = "sec"),
    tr(c("공적분 Johansen trace r = 0 (5% 임계값, 판정)", cocell(2, "jo_r0", "jo_r0_cv5", "jo_reject_r0"), cocell(1, "jo_r0", "jo_r0_cv5", "jo_reject_r0"))),
    paste0("<tr class='sec'><td colspan='3'>VAR 안정성(4변수, 두 만기 공통): 동반행렬 고유값의 최대 절댓값 · 시차 1: 2010년대 ", f(vr1$early, 3), ", 2020년대 ", f(vr1$late, 3),
           " · 시차 2: 2010년대 ", f(vr2$early, 3), ", 2020년대 ", f(vr2$late, 3), "</td></tr>")),
  "표 A3. 모형 진단",
  paste0("식 (1)은 전체 표본, GARCH-X는 식 (5)의 기간별 추정(2010\u{2013}2019년, 2020\u{2013}2026년)이다. u는 표준화 잔차다. Ljung\u{2013}Box와 ARCH LM의 귀무가설은 자기상관 없음, ARCH 효과 없음이다. ",
         "공적분의 귀무가설은 공적분 없음이고, 짝은 국고 3년\u{2013}미 2년, 국고 10년\u{2013}미 10년 금리 수준이다. VAR는 고유값 절댓값이 모두 1보다 작으면 안정이다.",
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
  b <- sub("<figcaption>(표|그림) [^.]+\\.", paste0("<figcaption>", k, "."), b)
  if (!is.null(from)) for (i in seq_along(from)) b <- gsub(from[i], to[i], b, fixed = TRUE)
  b }
html <- paste0("<!doctype html><html lang='ko'><head><meta charset='utf-8'><title>논문 표·그림</title><style>", css, "</style></head><body>",
  "<h1>논문 표·그림 (본문 순서)</h1>",
  "<p class='sub'>수치는 결과 파일(res)에서 자동 생성 · ", format(Sys.Date()), "</p>",
  F1, T1, T2, F2, TD, FD, TM, FM, TG, TA1, relabel(TA6, "표 A2"), TDX, relabel(T3, "표 B1", "식 (4)", "식 (B1)"),
  "</body></html>")
writeLines(html, OUT_HTML, useBytes = TRUE)
message("wrote ", OUT_HTML)

chrome <- "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"
OUT_PDF <- "reports/본문_표_초안.pdf"   # local preview only (not part of the submission file)
if (file.exists(chrome)) {
  args <- c("--headless=new", "--disable-gpu", "--no-pdf-header-footer", "--allow-file-access-from-files",
            paste0("--print-to-pdf=", shQuote(normalizePath(OUT_PDF, mustWork = FALSE))),
            shQuote(paste0("file://", normalizePath(OUT_HTML))))
  system2(chrome, args, stdout = FALSE, stderr = FALSE)
  message("wrote ", OUT_PDF)
}
