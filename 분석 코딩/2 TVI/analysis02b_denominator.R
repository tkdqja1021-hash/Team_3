# =====================================================================
# [본 분석 2-보충] 인프라 부족도의 '분모'를 바꾸면 인구밀도 문제가 사라지는가?
# 입력 : out/A2_검증_데이터.csv (본 분석 2단계 결과: 도로면적, 행정구역 면적, 인구밀도 포함)
# 비교 : ① 도로면적(로그)          - 7차 보고서·현재 분석
#        ② 행정구역 면적(로그)
#        ③ 행정구역 면적(로그 없음, 두 시설 합) - 8차 팀원 방식의 식
#        ④ 65세 이상 인구(로그)     - 면적이 아닌 인구 기준
# 각 경우: 엔트로피 가중치 → TVI → (TVI만) / (TVI + ln 인구밀도) 음이항 모형
# =====================================================================
suppressMessages({library(dplyr); library(readr)})
d <- read_csv("out/A2_검증_데이터.csv", show_col_types = FALSE)
norm <- function(x) (x - min(x)) / (max(x) - min(x))
z    <- function(x) (x - mean(x)) / sd(x)
ew   <- function(Z) { R <- sweep(Z, 2, colSums(Z), "/")
                      e <- -colSums(ifelse(R > 0, R * log(R), 0)) / log(nrow(Z)); g <- 1 - e; g / sum(g) }
V <- list(
  "① 도로면적(로그)"          = 1 - (norm(log1p(d$cam / d$road_km2)) + norm(log1p(d$xwalk / d$road_km2))) / 2,
  "② 행정구역면적(로그)"      = 1 - (norm(log1p(d$cam / d$area_km2)) + norm(log1p(d$xwalk / d$area_km2))) / 2,
  "③ 행정구역면적(로그없음)"  = 1 - norm((d$cam + d$xwalk) / d$area_km2),
  "④ 고령인구 1만명당(로그)"  = 1 - (norm(log1p(d$cam / d$e65_py * 1e4)) + norm(log1p(d$xwalk / d$e65_py * 1e4))) / 2)
res <- bind_rows(lapply(names(V), function(k) {
  I <- V[[k]]; w <- ew(cbind(d$nE, I)); TVI <- 100 * (w[1] * d$nE + w[2] * I)
  d$zT <- z(TVI)
  m1 <- MASS::glm.nb(death ~ zT + offset(log(acc)), data = d)
  m2 <- MASS::glm.nb(death ~ zT + zDens + offset(log(acc)), data = d)
  tibble("분모" = k, "가중치 E" = w[1], "가중치 I" = w[2],
         "I-인구밀도 ρ" = cor(I, log(d$dens), method = "spearman"),
         "TVI-치사율 ρ" = cor(TVI, d$CFR, method = "spearman"),
         "TVI IRR" = exp(coef(m1)[2]), "TVI IRR(밀도 통제)" = exp(coef(m2)[2]),
         "p(밀도 통제)" = summary(m2)$coef[2, 4])
}))
print(res %>% mutate(across(where(is.numeric), ~ round(.x, 3))), width = Inf)
writexl::write_xlsx(list("분모 비교" = res), "out/A2b_분모비교.xlsx")
