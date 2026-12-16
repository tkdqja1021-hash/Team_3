# =====================================================================
# [본 분석 4단계] 시군구별 2차 합병증 고위험군 수(N_imm)·합병증 발생 수(N_comp)
# 입력 : out/A1_TVI.csv         (시군구별 중상자 H, 65세·80세 이상 인년, TVI)
#        out/A3_NHDS_환자.csv   (환자 자료: 부트스트랩 신뢰구간용)
#        out/A3_비율.csv, out/A3_theta.csv
# 출력 : out/A4_규모.csv (분석용) / out/A4_규모.xlsx (한글)
#
#  p_i  = 80세 이상 인년 / 65세 이상 인년                (시군구 노인 중 80세 이상 비중)
#  s_i  = θ·p_i / (θ·p_i + 1 − p_i)                      (중상자 중 80세 이상으로 보정한 비중)
#  N_imm,i  = H_i × [ s_i·q_imm(80+) + (1 − s_i)·q_imm(65-79) ]
#  N_comp,i = H_i × [ s_i·q_imm(80+)·q_comp(80+) + (1 − s_i)·q_imm(65-79)·q_comp(65-79) ]
#  H_i는 2022~2024년 3년 합계 → N도 3년 합계, 연평균은 ÷3
#  전국 합계의 95% CI: 환자 재표본 부트스트랩 1,000회 (θ는 고정)
# 패키지: dplyr, readr, writexl
# =====================================================================
library(dplyr)
library(readr)
library(writexl)
OUT <- "out"
set.seed(2026)

d     <- read_csv(file.path(OUT, "A1_TVI.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
pt    <- read_csv(file.path(OUT, "A3_NHDS_환자.csv"), show_col_types = FALSE)
rates <- read_csv(file.path(OUT, "A3_비율.csv"), show_col_types = FALSE)
theta <- read_csv(file.path(OUT, "A3_theta.csv"), show_col_types = FALSE)$theta
q <- function(var, grp) rates[[var]][rates$g80 == grp]

# 1) 80세 이상 비중 보정
d <- d %>% mutate(p80 = e80_py / e65_py,
                  s80 = theta * p80 / (theta * p80 + 1 - p80))
cat(sprintf("θ = %.3f | p(80세 이상 비중) %.3f~%.3f → s(중상자 중 80세 이상) %.3f~%.3f\n",
            theta, min(d$p80), max(d$p80), min(d$s80), max(d$s80)))

# 2) 시군구별 규모 (3년 합계)
scale_fun <- function(H, s, qi8, qi6, qc8, qc6) list(
  imm  = H * (s * qi8 + (1 - s) * qi6),
  comp = H * (s * qi8 * qc8 + (1 - s) * qi6 * qc6))
r <- scale_fun(d$serious, d$s80, q("q_imm", "80+"), q("q_imm", "65-79"), q("q_comp", "80+"), q("q_comp", "65-79"))
d <- d %>% mutate(N_imm = r$imm, N_comp = r$comp,
                  N_imm_yr = N_imm / 3, N_comp_yr = N_comp / 3,
                  imm_per10m = 1e5 * N_imm / e65_py)       # 고령인구 10만 명당(3년 인년 기준)

# 3) 전국 합계 + 부트스트랩 CI
wr <- function(df) df %>% group_by(g80) %>% summarise(
  qi = sum(imm * WEIGHT) / sum(WEIGHT), qc = sum((comp * WEIGHT)[imm == 1]) / sum(WEIGHT[imm == 1]), .groups = "drop")
tot <- function(rt) { g <- function(v, a) rt[[v]][rt$g80 == a]
  x <- scale_fun(d$serious, d$s80, g("qi", "80+"), g("qi", "65-79"), g("qc", "80+"), g("qc", "65-79"))
  c(imm = sum(x$imm), comp = sum(x$comp)) }
boot <- t(sapply(1:1000, function(b) tot(wr(pt[sample.int(nrow(pt), replace = TRUE), ]))))
nat <- tibble(항목 = c("고위험군 수", "합병증 발생 수"),
              `3년 합계` = c(sum(d$N_imm), sum(d$N_comp)),
              `연평균` = `3년 합계` / 3,
              `연평균 하한(95%)` = apply(boot, 2, quantile, .025) / 3,
              `연평균 상한(95%)` = apply(boot, 2, quantile, .975) / 3)
cat(sprintf("\n중상자 %s명(3년) →\n", format(sum(d$serious), big.mark = ",")))
print(nat %>% mutate(across(-항목, ~ round(.x))))

# 4) TVI 5분위별
q5 <- d %>% group_by(TVI_q5) %>% summarise(
  시군구 = n(), 중상자 = sum(serious), 고위험군_연 = sum(N_imm_yr), 합병증_연 = sum(N_comp_yr),
  `80세이상 비중` = mean(s80), 고위험군_10만명당 = 1e5 * sum(N_imm) / sum(e65_py), .groups = "drop") %>%
  mutate(고위험군_비중 = 100 * 고위험군_연 / sum(고위험군_연))
cat("\nTVI 5분위별 (연평균)\n"); print(q5 %>% mutate(across(where(is.double), ~ round(.x, 1))))
cat("\n시군구 고령 10만 명당 고위험군과 TVI의 순위상관:", round(cor(d$imm_per10m, d$TVI, method = "spearman"), 3),
    "| 중상·사망률 S와:", round(cor(d$imm_per10m, 1e5 * (d$serious + d$death) / d$e65_py, method = "spearman"), 3), "\n")
cat("\n고위험군(연평균) 많은 10곳\n")
print(d %>% arrange(desc(N_imm)) %>% select(sido, sgg, serious, s80, N_imm_yr, N_comp_yr, TVI) %>%
        mutate(across(c(s80, N_imm_yr, N_comp_yr, TVI), ~ round(.x, 2))) %>% head(10))

# 5) 저장
write_excel_csv(d, file.path(OUT, "A4_규모.csv"))
write_xlsx(list(
  "시군구별 규모" = d %>% arrange(desc(N_imm)) %>% transmute(
    "시군구코드" = code, "시도" = sido, "시군구" = sgg, "TVI" = round(TVI, 2), "TVI 5분위" = TVI_q5,
    "중상자(3년)" = serious, "65세이상 중 80세이상 비중" = round(p80, 4), "중상자 중 80세이상 비중(보정)" = round(s80, 4),
    "고위험군(3년)" = round(N_imm, 1), "합병증(3년)" = round(N_comp, 1),
    "고위험군(연평균)" = round(N_imm_yr, 1), "합병증(연평균)" = round(N_comp_yr, 1),
    "고위험군(고령 10만명당)" = round(imm_per10m, 1)),
  "전국 합계" = nat %>% mutate(across(-항목, ~ round(.x, 1))),
  "TVI 5분위" = q5 %>% rename("TVI 5분위" = TVI_q5, "중상자(3년)" = 중상자, "고위험군(연평균)" = 고위험군_연,
                              "합병증(연평균)" = 합병증_연, "고위험군(고령 10만명당)" = 고위험군_10만명당,
                              "고위험군 비중(%)" = 고위험군_비중)),
  file.path(OUT, "A4_규모.xlsx"))
cat("\n저장 완료: out/A4_규모.csv, out/A4_규모.xlsx\n")
