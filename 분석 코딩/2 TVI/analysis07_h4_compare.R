# =====================================================================
# [확인 가설 H4 + 두 지역 비교] "적게 나지만 치명적이다"
# 입력 : out/A5_부담.csv (시군구별 사고·사망·중상자·인구·TVI·고위험군·부담), out/A2_검증_데이터.csv (행정구역 면적)
# 출력 : out/A7_H4_두지역비교.xlsx (한글)
#
#  사망률 = 사고율 × 치사율   (사망/고령인구 = 사고/고령인구 × 사망/사고)
#  → 두 지역의 사망률 비(MRR) = 사고율 비(ARR) × 치사율 비(CFRR)
#  → ln(MRR) = ln(ARR) + ln(CFRR)  :  사망률 차이 중 치사율이 설명하는 몫 = ln(CFRR) / ln(MRR)
#  비교 1 : TVI 5분위 Q5(농촌형) vs Q1(도시형)
#  비교 2 : TVI 상위 20% vs 나머지 80%
#  95% CI : 포아송 근사 (사망률·사고율 비: √(1/a+1/b), 치사율 비: √(1/d1−1/n1+1/d0−1/n0))
# 패키지: dplyr, readr, tidyr, writexl
# =====================================================================
library(dplyr)
library(readr)
library(tidyr)
library(writexl)
OUT <- "out"
d <- read_csv(file.path(OUT, "A5_부담.csv"), col_types = cols(code = "c"), show_col_types = FALSE) %>%
  mutate(top20 = rank(-TVI, ties.method = "first") <= 46) %>%
  left_join(read_csv(file.path(OUT, "A2_검증_데이터.csv"), col_types = cols(code = "c"), show_col_types = FALSE) %>%
              select(code, area_km2), by = "code")                 # 인구밀도용 행정구역 면적(본 분석 2단계)

summ <- function(g) g %>% summarise(
  시군구 = n(), 고령인년 = sum(e65_py), 사고 = sum(acc), 사망 = sum(death), 중상자 = sum(serious),
  고위험군_연 = sum(N_imm_yr), 부담_억 = sum(B_tot) / 1e8, .groups = "drop") %>%
  mutate(고령비율 = NA_real_,
         사고율 = 1e5 * 사고 / 고령인년, 치사율 = 100 * 사망 / 사고, 사망률 = 1e5 * 사망 / 고령인년,
         중상사망률 = 1e5 * (중상자 + 사망) / 고령인년,
         고위험군_10만 = 1e5 * 고위험군_연 / (고령인년 / 3), 부담_10만_만원 = 부담_억 * 1e8 / (고령인년 / 3) * 1e5 / 1e4)

decomp <- function(x1, x0, label) {                       # x1: 비교 지역, x0: 기준 지역
  rr <- function(est, se) c(est = est, lo = est * exp(-1.96 * se), hi = est * exp(1.96 * se))
  MRR  <- rr((x1$사망 / x1$고령인년) / (x0$사망 / x0$고령인년), sqrt(1 / x1$사망 + 1 / x0$사망))
  ARR  <- rr((x1$사고 / x1$고령인년) / (x0$사고 / x0$고령인년), sqrt(1 / x1$사고 + 1 / x0$사고))
  CFRR <- rr((x1$사망 / x1$사고) / (x0$사망 / x0$사고), sqrt(1 / x1$사망 - 1 / x1$사고 + 1 / x0$사망 - 1 / x0$사고))
  tibble(비교 = label, 지표 = c("사망률 비", "사고율 비", "치사율 비"),
         비 = c(MRR["est"], ARR["est"], CFRR["est"]), 하한 = c(MRR["lo"], ARR["lo"], CFRR["lo"]),
         상한 = c(MRR["hi"], ARR["hi"], CFRR["hi"]),
         `ln 기여(%)` = 100 * log(c(MRR["est"], ARR["est"], CFRR["est"])) / log(MRR["est"]))
}

# 1) 분위별 요약
q <- d %>% group_by(TVI_q5) %>% summ()
cat("TVI 5분위별: 사망률 = 사고율 × 치사율\n")
print(q %>% select(TVI_q5, 사고율, 치사율, 사망률) %>% mutate(across(-TVI_q5, ~ round(.x, 2))))

# 2) 두 지역 비교: Q5 vs Q1, 상위 20% vs 나머지
q5 <- q %>% filter(TVI_q5 == 5); q1 <- q %>% filter(TVI_q5 == 1)
tp <- d %>% filter(top20) %>% summ(); rest <- d %>% filter(!top20) %>% summ()
dc <- bind_rows(decomp(q5, q1, "Q5(농촌형) vs Q1(도시형)"), decomp(tp, rest, "TVI 상위 20% vs 나머지 80%"))
cat("\n[H4] 사망률 비의 분해: ln(사망률 비) = ln(사고율 비) + ln(치사율 비)\n")
print(dc %>% mutate(across(where(is.double), ~ round(.x, 2))))

# 3) 결론용 두 지역 비교표 (Q5 vs Q1)
cmp <- bind_rows(q5 %>% mutate(지역 = "Q5 농촌형(TVI 높음)"), q1 %>% mutate(지역 = "Q1 도시형(TVI 낮음)"))
pop <- d %>% group_by(TVI_q5) %>% summarise(E = 100 * sum(e65_py) / sum(tot_py), dens = sum(tot_py / 3) / sum(area_km2), .groups = "drop")
cmp <- cmp %>% left_join(pop, by = "TVI_q5")
tab <- cmp %>% transmute(지역, `시군구 수` = 시군구, `65세이상 비율(%)` = E, `인구밀도(명/㎢)` = dens,
                         `사고율(고령 10만 인년당)` = 사고율, `치사율(%)` = 치사율, `사망률(고령 10만 인년당)` = 사망률,
                         `중상·사망률(고령 10만 인년당)` = 중상사망률, `고위험군(연, 명)` = 고위험군_연,
                         `고위험군(고령 10만명당, 연)` = 고위험군_10만, `부담 총액(억원/년)` = 부담_억,
                         `부담(고령 10만명당, 만원/년)` = 부담_10만_만원) %>%
  pivot_longer(-지역, names_to = "항목", values_to = "값") %>% pivot_wider(names_from = 지역, values_from = 값) %>%
  mutate(`배수(Q5÷Q1)` = `Q5 농촌형(TVI 높음)` / `Q1 도시형(TVI 낮음)`)
cat("\n결론용 두 지역 비교 (Q5 vs Q1)\n"); print(tab %>% mutate(across(where(is.double), ~ round(.x, 2))), width = Inf)

# 4) 저장
write_xlsx(list("H4 사망률 분해" = dc %>% mutate(across(where(is.double), ~ round(.x, 3))) %>%
                  rename("비(비교÷기준)" = 비, "95% 하한" = 하한, "95% 상한" = 상한, "사망률 차이 중 기여(%)" = `ln 기여(%)`),
                "두 지역 비교" = tab %>% mutate(across(where(is.double), ~ round(.x, 2))),
                "5분위 요약" = q %>% select(-고령비율) %>% mutate(across(where(is.double), ~ round(.x, 2))) %>%
                  rename("TVI 5분위" = TVI_q5, "65세이상 인년" = 고령인년, "고위험군(연)" = 고위험군_연, "부담(억원/년)" = 부담_억,
                         "사고율(10만명당)" = 사고율, "치사율(%)" = 치사율, "사망률(10만명당)" = 사망률, "중상사망률(10만명당)" = 중상사망률,
                         "고위험군(10만명당)" = 고위험군_10만, "부담(10만명당, 만원)" = 부담_10만_만원)),
           file.path(OUT, "A7_H4_두지역비교.xlsx"))
cat("\n저장 완료: out/A7_H4_두지역비교.xlsx\n")
