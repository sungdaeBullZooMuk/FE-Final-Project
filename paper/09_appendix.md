<!--
부록 (v9 구성 11-29, 분량 조절 11-29, 논문체·수식 정리 11-30, 부록 C 파일 대응표 11-30). 표 A1–A3, B1은 code/05_paper_tables.R가 만든다(06_paper_draft.R가 번호를 바꿔 붙인다). 표 A3은 모형 진단(TDX).
부록 B는 이 연구의 처음 설계(11-14 개요, v6, v7) 결과다. 숫자는 res$paper, res$part3, res$part4와 같다.
충격 성격 표(옛 B2), 변동성 표(옛 B3), 표본외 비교 전체, 14개 Holm 표, 경제적 크기 표, 조건 견고성 표는 분량 때문에 결과 파일에만 둔다.
재현 위치: 표 3·그림 3 = res$part5, 표 4–5·그림 4·표 A3의 GARCH-X·VAR 진단 = res$part6, 공적분 = res$part4, 나머지 = res$paper, res$diagnostics.
-->

## 부록

### A. 추가 표

[[표 A1]]

[[표 A2]]

[[표 A3]]

### B. 보조 분석: 같은 크기의 충격은 언제 더 넘어오나

본문은 두 기간 사이에 미국 몫이 왜 커졌는지를 다룬다. 이 부록은 같은 자료로 "같은 크기의 미국 충격이 어떤 날 더 넘어오는가"를 검정한 보조 분석이다. 가설과 판정 규칙은 추정 전에 정했다.

**조건 변수.** 세 가설마다 대표 변수 하나를 정했다. 정책 기대 $G$는 |국고채 1년 금리 − 기준금리|(ECOS), 외국인 수급 $F$는 한국거래소의 외국인 3년 국채선물 일별 순매수를 누적해 250거래일 이동 $z$점수로 바꾼 값(2009년은 준비 구간), 위험회피 $V$는 $\log$ VIX(FRED)다. 모두 한국 $t$일 마감 시점에 알려진 값이다.

**방법.** 표준화한 $w(t) = (G, F, V)'$와 충격의 상호작용으로 전이 계수가 조건에 따라 달라지는지 본다.

$$
\begin{aligned}
\Delta y(t+1) = {} & \alpha + \big(\beta_0 + \beta_1 G(t) + \beta_2 F(t) + \beta_3 V(t)\big)\, s(t) + \gamma' w(t) + \rho\, \Delta y(t) + \delta' D(t) \\
& + \big[\theta_1\, \mathrm{trend}(t) + \theta_2\, \mathrm{trend}(t)\, s(t)\big] + \varepsilon(t+1)
\end{aligned} \tag{B1}
$$

$\mathrm{trend}(t)$는 선형 시간 추세다.

예측 부호는 세 조건 모두 +(전이를 키움)로 정했지만, 각 조건에는 전이를 키우는 경로와 줄이는 경로가 모두 있으므로(강규호·서영경 2022; 강현주·이효섭 2023; Kalemli-Özcan 2019; Miyajima, Mohanty and Chan 2012) 검정은 양측으로 한다. 외국인 수급은 식 (B1)의 $s$를 상승분 $s^+$와 하락분 $s^-$로 나눈 식에서 $s^+ \times F$ 항으로 판정한다. 추세가 있는 설정 1과 없는 설정 2에서 각각 6개 검정에 Holm 보정을 하고, 두 설정 모두에서 통과하면 "유의", 한 설정에서만 통과하면 "설정 의존"으로 판정한다. 충격의 성격과 변동성에 대한 검정도 같은 방식으로 미리 정했다. 충격 성격은 Hoek, Kamin and Yoldas(2022)를 따라 $s(t)$와 NASDAQ 수익률의 부호가 반대인 날을 통화정책형으로 분류한 일별 근사다.

**결과.** 시장 조건은 전이를 키우지 않았다(표 B1). 3년물에서는 어떤 조건도 전이를 바꾸지 않고(결합 Wald $p$ = 0.13, 0.22), 10년물에서 유의한 계수는 모두 예측과 반대인 음수다. VIX가 1 표준편차 높으면 전이 계수가 0.034–0.035 작지만, 이 효과는 2020년 이후에 몰려 있고 미국 신용 스프레드를 함께 넣으면 사라진다($p$ = 0.46). 충격의 성격은 10년물 전이를 가른다. 통화정책형 날의 전이 계수는 0.381, 성장형 날은 0.238이고, 수익률곡선에 따른 분류(Cieslak and Pang 2021에서 착안, Holm $p$ = 0.002)와 표본외 예측의 Clark and West(2007) 검정(Holm $p$ < 0.001)에서도 같은 결론이 나온다. 다만 Giacomini and White(2006) 검정은 보정 뒤 5%를 넘었다(Holm $p$ = 0.058). 3년물에서는 어느 점검도 통과하지 못했다. 위험회피가 변동성 전이를 바꾸는지, 미국 정보가 1,000일 롤링 창의 변동성 예측(QLIKE, Patton 2011)을 개선하는지 본 네 검정은 모두 확인되지 않았다(Holm $p$ = 1.000). 같은 GARCH 예측으로 구한 1% VaR의 위반율은 1.4–1.6%(RiskMetrics는 1.9%)로 기대값보다 높았다(Kupiec 1995).

**본문과의 관계.** 하루하루의 시장 조건이 만드는 전이 차이(미국 10bp 충격 기준 1 표준편차당 0.1–0.8bp)는 두 기간 사이에 커진 10년물 전이(1.4bp)보다 작다. 시장 조건이 전이 강화를 설명하지는 못한다는 뜻이다. 반면 10년물에서 통화정책형 날과 성장형 날의 전이 차이(1.4bp)는 기간 사이에 커진 전이와 크기가 같으므로, 2020년대에 통화정책형 충격이 늘어난 것이 전이 강화의 일부를 설명할 가능성은 배제되지 않는다(7.3절).

[[표 B1]]

### C. 재현 방법

재현 자료는 R 코드 파일(`Team15_rcode.R`), 자료 파일(`Data_team15.csv`), 결과 파일(`Team15_result.RData`)의 세 파일이다. 코드와 자료 파일을 같은 폴더에 두고 `Rscript Team15_rcode.R`을 실행하면 `output/` 폴더에 모든 결과가 만들어진다. 실행 시간은 컴퓨터에 따라 약 10–30분이며, 대부분은 롤링 GARCH 변동성 예측과 블록 부트스트랩에 쓰인다. 필요한 R 패키지는 sandwich, lmtest, zoo, urca, tseries, glmnet, strucchange, rugarch, ggplot2, vars이고, 난수 시드는 2026으로 고정했다.

코드는 세 부분으로 되어 있다. 1부는 자료 수집 코드로, ECOS API 키와 한국거래소·금융감독원의 수동 내려받기 자료가 필요해 실행되지 않도록 묶어 두었다. 2부는 제공한 자료 파일에서 시작하는 분석 전체로, 결과 파일(리스트 `res`)과 `output/tables/`의 CSV 파일을 만든다. 3부는 이 논문의 그림 1–4(`output/figures/paper_figure*.svg`)와, 모든 표를 논문의 순서와 번호, 주석 그대로 모은 `output/report/paper_tables.html`을 만든다. 각 표·그림의 수치가 들어 있는 파일은 다음과 같다.

| 논문 | `output/tables/`의 파일 |
|---|---|
| 표 1, 표 2 | `paper_table1.csv`, `paper_table2.csv` |
| 표 3, 그림 3 | `table10_part5_confirmatory.csv`, `table10b_part5_period_stats.csv`, `table10d_part5_var_fevd.csv`, `table10e_part5_conditional_vr_year.csv` |
| 표 4, 그림 4 | `table11_part6_confirmatory.csv`, `table11b_part6_cirf.csv`, `table11d_part6_direct.csv` |
| 표 5 | `table11e_part6_variance_channel.csv` |
| 6절 견고성 | `table10c_part5_robustness.csv`, `table11c_part6_robustness.csv` |
| 7.2절 반사실 계산 | `table10g_part5_counterfactual.csv` |
| 표 A1, 표 A2 | `appendixA_unit_root.csv`, `granger_exogeneity.csv` |
| 표 A3 | `diagnostics.csv`, `table11e_part6_variance_channel.csv`, `table11f_part6_var_roots.csv`, `table9j_part4_cointegration.csv` |
| 표 B1 | `paper_table3.csv` |
