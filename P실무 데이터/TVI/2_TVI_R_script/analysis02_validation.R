# =====================================================================
# [본 분석 2단계] TVI 타당성 검증
# 입력 : out/A1_TVI.csv (본 분석 1단계), out/01_시군구_경계.gpkg (인구밀도용 행정구역 면적)
# 출력 : out/A2_검증.xlsx (한글 열 이름, 시트: 5분위, 순위상관, 음이항, 인구밀도통제)
#
#  ① 5분위 비교 : TVI 5분위별 치사율(CFR)·중상사망률(S)·사고율(AR)
#                  (분위 안 시군구를 합친 뒤 계산: 사망 합 / 사고 합 → 작은 군 영향 줄임)
#  ② 순위상관   : TVI·E·I와 CFR·S·AR의 스피어만 ρ
#  ③ 음이항 회귀 : 사망자 수 ~ 설명변수 + offset(ln 사고 건수)
#                  → 계수 exp(β) = IRR: '사고 1건당 사망 위험'이 몇 배 되는지 (= 치사율 비)
#                  M1 E만 → M2 +단속장비 부족 → M3 +횡단보도 부족 (AIC가 줄면 설명력 추가)
#  ④ 인구밀도 통제: M4 = M3 + ln(인구밀도) → 인프라 부족도가 '농촌성'의 대리변수인지 점검
#                  M5 = TVI만, M6 = TVI + ln(인구밀도)
#  ⑤ 다중공선성(VIF)과 인구밀도 삼분위별 분석: 비슷한 밀도의 시군구끼리만 비교해도 관계가 남는지
#  변수는 모두 표준화(z): IRR = 1 표준편차 증가할 때의 배수
# 패키지: dplyr, readr, MASS, sf, writexl
# =====================================================================
library(dplyr)
library(readr)
library(sf)
library(writexl)
nb <- MASS::glm.nb                                 # MASS를 library로 부르면 dplyr::select와 충돌 → 이렇게 사용

OUT <- "out"
d <- read_csv(file.path(OUT, "A1_TVI.csv"), col_types = cols(code = "c"), show_col_types = FALSE)

# 0) 결과 지표 + 인구밀도
sf_use_s2(TRUE)
g <- st_read(file.path(OUT, "01_시군구_경계.gpkg"), quiet = TRUE)
area <- tibble(code = g$code, area_km2 = as.numeric(st_area(g)) / 1e6)
d <- d %>% left_join(area, by = "code") %>% mutate(
  CFR  = 100 * death / acc,
  S    = 1e5 * (serious + death) / e65_py,
  AR   = 1e5 * acc / e65_py,
  dens = (tot_py / 3) / area_km2)                  # 연평균 인구 / 행정구역 면적(명/㎢)
z <- function(x) (x - mean(x)) / sd(x)
d <- d %>% mutate(zE = z(nE), zC = z(1 - nC), zX = z(1 - nX),   # zC, zX: 클수록 '부족'
                  zTVI = z(TVI), zDens = z(log(dens)))

# ① 5분위 비교
q5 <- d %>% group_by(TVI_q5) %>% summarise(
  시군구 = n(), TVI = mean(TVI), 사고 = sum(acc), 사망 = sum(death), 중상자 = sum(serious), 고령인년 = sum(e65_py),
  .groups = "drop") %>%
  mutate(치사율 = 100 * 사망 / 사고, 중상사망률 = 1e5 * (중상자 + 사망) / 고령인년, 사고율 = 1e5 * 사고 / 고령인년)
cat("① TVI 5분위별 결과 지표 (분위 합산)\n")
print(q5 %>% mutate(across(c(TVI, 치사율, 중상사망률, 사고율), ~ round(.x, 1))) %>% select(-고령인년))

# ② 순위상관
rho <- function(x, y) { t <- suppressWarnings(cor.test(x, y, method = "spearman")); c(rho = unname(t$estimate), p = t$p.value) }
rt <- expand.grid(지표 = c("TVI", "E", "I"), 결과 = c("CFR", "S", "AR"), stringsAsFactors = FALSE) %>%
  rowwise() %>% mutate(r = list(rho(d[[지표]], d[[결과]]))) %>%
  mutate(rho = r["rho"], p = r["p"]) %>% select(-r) %>% ungroup()
cat("\n② 스피어만 순위상관\n"); print(rt %>% mutate(rho = round(rho, 3), p = signif(p, 2)))

# ③④ 음이항 회귀
forms <- list(
  M1 = death ~ zE,
  M2 = death ~ zE + zC,
  M3 = death ~ zE + zC + zX,
  M4 = death ~ zE + zC + zX + zDens,
  M5 = death ~ zTVI,
  M6 = death ~ zTVI + zDens)
fit <- lapply(forms, function(f) nb(update(f, . ~ . + offset(log(acc))), data = d))
irr <- bind_rows(lapply(names(fit), function(k) {
  m <- fit[[k]]; s <- summary(m)$coefficients; ci <- suppressMessages(confint.default(m))
  v <- rownames(s)[-1]
  tibble(모형 = k, 변수 = v, IRR = exp(s[v, 1]), 하한 = exp(ci[v, 1]), 상한 = exp(ci[v, 2]),
         p = s[v, 4], AIC = AIC(m), theta = m$theta)
}))
lab <- c(zE = "고령 인구 비율", zC = "단속장비 부족", zX = "횡단보도 부족", zDens = "ln 인구밀도", zTVI = "TVI")
irr <- irr %>% mutate(변수 = lab[변수])
cat("\n③④ 음이항 회귀: 사망 ~ X + offset(ln 사고)   (IRR = 1 표준편차당 치사율 배수)\n")
print(irr %>% mutate(across(c(IRR, 하한, 상한), ~ round(.x, 3)), p = signif(p, 2), AIC = round(AIC, 1), theta = round(theta, 1)),
      n = 30)

cat("\nln 인구밀도와의 순위상관: E", round(cor(d$E, log(d$dens), method = "spearman"), 3),
    "| I", round(cor(d$I, log(d$dens), method = "spearman"), 3),
    "| TVI", round(cor(d$TVI, log(d$dens), method = "spearman"), 3), "\n")

# ⑤ 다중공선성 + 인구밀도 삼분위별 분석
vif <- diag(solve(cor(d[, c("zE", "zC", "zX", "zDens")])))
cat("\n⑤ VIF(10 이상이면 변수끼리 너무 겹쳐 효과를 나누기 어려움):\n"); print(round(vif, 1))
d <- d %>% mutate(dens_t = ntile(log(dens), 3))
strat <- bind_rows(lapply(1:3, function(k) {
  dk <- d %>% filter(dens_t == k)
  m <- nb(death ~ zE + zC + zX + offset(log(acc)), data = dk); s <- summary(m)$coefficients
  tibble(밀도삼분위 = k, 시군구 = nrow(dk), 인구밀도_중앙값 = median(dk$dens),
         ρ_TVI_CFR = cor(dk$TVI, dk$CFR, method = "spearman"), ρ_I_CFR = cor(dk$I, dk$CFR, method = "spearman"),
         변수 = lab[rownames(s)[-1]], IRR = exp(s[-1, 1]), p = s[-1, 4])
}))
cat("인구밀도 삼분위별 (1: 농촌, 3: 도시)\n")
print(strat %>% mutate(across(c(인구밀도_중앙값, ρ_TVI_CFR, ρ_I_CFR, IRR), ~ round(.x, 2)), p = signif(p, 2)))

# 5) 저장
write_xlsx(list(
  "① 5분위" = q5 %>% rename("TVI 5분위" = TVI_q5, "평균 TVI" = TVI, "65세이상 인년" = 고령인년,
                            "치사율(%)" = 치사율, "중상사망률(10만명당)" = 중상사망률, "사고율(10만명당)" = 사고율),
  "② 순위상관" = rt %>% rename("순위상관 ρ" = rho, "유의확률 p" = p),
  "③④ 음이항" = irr %>% rename("하한(95%)" = 하한, "상한(95%)" = 상한, "유의확률 p" = p, "과산포 θ" = theta),
  "⑤ 밀도삼분위" = strat %>% rename("인구밀도 중앙값(명/㎢)" = 인구밀도_중앙값, "TVI-치사율 ρ" = ρ_TVI_CFR,
                                   "I-치사율 ρ" = ρ_I_CFR, "유의확률 p" = p),
  "⑤ VIF" = tibble(변수 = lab[names(vif)], VIF = round(vif, 2))),
  file.path(OUT, "A2_검증.xlsx"))
write_excel_csv(d, file.path(OUT, "A2_검증_데이터.csv"))
cat("\n저장 완료: out/A2_검증.xlsx, out/A2_검증_데이터.csv\n")
