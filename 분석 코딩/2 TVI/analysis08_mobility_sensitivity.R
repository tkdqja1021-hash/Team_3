# =====================================================================
# [보완 분석] 사고 장소 ≠ 거주지 문제: 유동인구가 많은 도심을 빼도 결과가 유지되는가
# 입력 : out/A2_검증_데이터.csv (TVI, 사고·사망·인구, 인구밀도)
# 출력 : out/A8_유동인구민감도.xlsx (한글)
#  유동인구 과다 지역의 판정 = 사고율(거주 노인 대비 사고)이 비정상적으로 높은 곳
#   조건 A: 사고율 상위 5% (11곳)
#   조건 B: 사고율이 사분위범위 1.5배 밖(위쪽)
#   조건 C: 대도시 원도심 '중구·종로구·동구' 계열 (서울 종로·중구, 부산 중구·동구, 대구 중구, 인천 중구·동구, 광주 동구, 대전 중구·동구, 울산 중구)
#  각 조건에서 다시 계산: TVI–치사율 순위상관, Q5/Q1 치사율 비, 음이항(TVI / TVI+인구밀도), 사망률 분해
# =====================================================================
library(dplyr); library(readr); library(writexl)
OUT <- "out"
d0 <- read_csv(file.path(OUT, "A2_검증_데이터.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
q <- quantile(d0$AR, c(.25, .75)); fence <- q[2] + 1.5 * (q[2] - q[1])
core_cbd <- c("11110", "11140", "26110", "26170", "27110", "28110", "28140", "29110", "30110", "30140", "31110")
excl <- list(
  "전체 229곳"               = character(0),
  "A: 사고율 상위 5% 제외"   = d0$code[rank(-d0$AR, ties.method = "first") <= round(0.05 * nrow(d0))],
  "B: 사고율 극단값 제외"    = d0$code[d0$AR > fence],
  "C: 대도시 원도심 제외"    = core_cbd)
z <- function(x) (x - mean(x)) / sd(x)
run <- function(lab, drop) {
  d <- d0 %>% filter(!code %in% drop) %>% mutate(zT = z(TVI), zD = z(log(dens)), q5 = ntile(TVI, 5))
  g <- d %>% group_by(q5) %>% summarise(acc = sum(acc), death = sum(death), pop = sum(e65_py), .groups = "drop")
  h <- g %>% filter(q5 == 5); l <- g %>% filter(q5 == 1)
  cfrr <- (h$death / h$acc) / (l$death / l$acc); arr <- (h$acc / h$pop) / (l$acc / l$pop); mrr <- cfrr * arr
  m1 <- MASS::glm.nb(death ~ zT + offset(log(acc)), data = d)
  m2 <- MASS::glm.nb(death ~ zT + zD + offset(log(acc)), data = d)
  tibble(조건 = lab, 시군구 = nrow(d), 제외 = paste(d0$sgg[d0$code %in% drop], collapse = ", "),
         `TVI-치사율 ρ` = cor(d$TVI, d$CFR, method = "spearman"),
         `치사율 비(Q5÷Q1)` = cfrr, `사고율 비(Q5÷Q1)` = arr, `사망률 비(Q5÷Q1)` = mrr,
         `치사율 기여(%)` = 100 * log(cfrr) / log(mrr),
         `TVI IRR` = exp(coef(m1)[2]), `TVI IRR(밀도 통제)` = exp(coef(m2)[2]), `p(밀도 통제)` = summary(m2)$coef[2, 4])
}
res <- bind_rows(lapply(names(excl), function(k) run(k, excl[[k]])))
cat(sprintf("사고율 극단값 기준(Q3 + 1.5×IQR): %.1f\n\n", fence))
print(res %>% select(-제외) %>% mutate(across(where(is.double), ~ round(.x, 3))), width = Inf)
cat("\n제외된 시군구\n"); for (i in 2:4) cat(res$조건[i], ":", res$제외[i], "\n")
write_xlsx(list("유동인구 민감도" = res %>% mutate(across(where(is.double), ~ round(.x, 3))) %>% rename("제외 시군구" = 제외)),
           file.path(OUT, "A8_유동인구민감도.xlsx"))
