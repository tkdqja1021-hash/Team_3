# =====================================================================
# [본 분석 5단계] 잠재적 의료·간병 부담 (연평균)
# 입력 : out/A4_규모.csv (시군구별 N_imm, N_comp, TVI)
#        out/A3_NHDS_환자.csv (재원일수 추정·부트스트랩용), out/A3_pi_k.csv
# 출력 : out/A5_부담.csv (분석용) / out/A5_부담.xlsx (한글)
#
#  입원일수 부담 ΔD_i = 장기 입원 항 + 합병증 추가 항   (÷3 → 연평균)
#    장기 입원 항 = N_imm,i × (LOS̄_imm,0 − LOS̄_all) / 3
#        고위험군은 '21일 이상 입원'을 정의에 포함하므로 이 차이는 정의상 양수 → '추가'가 아닌 '장기 입원 규모'로 해석
#    합병증 추가 항 = N_comp,i × ΔLOS_comp / 3
#        ΔLOS_comp: 고위험군 안에서 합병증 유무에 따른 재원일수 차이 (연령군·주진단·이송 보정 가중회귀, HC1 표준오차)
#        긴 입원이 합병증을 늘리는 역방향(시간 의존 편향) 때문에 상한으로 해석
#  부담 B_i = ΔD_i × (c_day + c_care)
#    c_day : 1일 진료비 = 표 11-3(의·치과 입원) 상병별 진료비 ÷ 입원일수를 고위험군 상병 구성비 π_k로 가중평균
#    c_care: 1일 간병비 101,207원 (건보공단, 급성기 병원 개인 간병인) / 하한: × 사적 간병률 59.9%
#  95% CI: 환자 재표본 1,000회 (q_imm, q_comp, LOS 3개 모수를 함께 다시 추정)
# 패키지: dplyr, readr, sandwich, writexl
# =====================================================================
library(dplyr)
library(readr)
library(writexl)
OUT <- "out"
set.seed(2026)

d   <- read_csv(file.path(OUT, "A4_규모.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
pt  <- read_csv(file.path(OUT, "A3_NHDS_환자.csv"), show_col_types = FALSE) %>% mutate(k = substr(dx, 1, 3))
pik <- read_csv(file.path(OUT, "A3_pi_k.csv"), show_col_types = FALSE)

# 1) 단가
C_CARE <- 101207; PRIVATE <- 0.599
hira <- tibble(k = c("S06", "S22", "S82", "S32", "S72"),                      # 표 11-3: 진료비(천원), 입원일수
               cost_k = c(154073195, 49860335, 62385355, 44362608, 31539976),
               days_k = c(621529, 251340, 266669, 211842, 140839)) %>%
  mutate(cday_k = cost_k * 1000 / days_k)
cd <- hira %>% inner_join(pik %>% select(k, pi), by = "k") %>% mutate(pi = pi / sum(pi))
C_DAY <- sum(cd$pi * cd$cday_k)
cat("상병별 1일 진료비(원):", paste(cd$k, round(cd$cday_k), collapse = " / "), "\n")
cat(sprintf("가중평균 1일 진료비 c_day = %s원 | 1일 간병비 c_care = %s원\n",
            format(round(C_DAY), big.mark = ","), format(C_CARE, big.mark = ",")))

# 2) 재원일수 모수
wmean <- function(x, w) sum(x * w) / sum(w)
los_params <- function(df) {
  hi <- df %>% filter(imm == 1)
  m  <- lm(los ~ comp + factor(g80) + factor(k) + xfer, data = hi, weights = WEIGHT)
  list(all = wmean(df$los, df$WEIGHT), imm0 = with(hi[hi$comp == 0, ], wmean(los, WEIGHT)),
       dcomp = unname(coef(m)["comp"]), m = m)
}
lp <- los_params(pt)
se <- sqrt(diag(sandwich::vcovHC(lp$m, type = "HC1")))["comp"]
cat(sprintf("\nLOS̄_all %.1f일 | LOS̄_imm,0 %.1f일 → 장기 입원 차이 %.1f일\nΔLOS_comp %.1f일 (95%% CI %.1f~%.1f)\n",
            lp$all, lp$imm0, lp$imm0 - lp$all, lp$dcomp, lp$dcomp - 1.96 * se, lp$dcomp + 1.96 * se))

# 3) 시군구별 입원일수·부담 (연평균)
d <- d %>% mutate(
  D_long = N_imm  * (lp$imm0 - lp$all) / 3,     # 장기 입원 항
  D_comp = N_comp * lp$dcomp / 3,               # 합병증 추가 항
  D_tot  = D_long + D_comp,
  B_med  = D_tot * C_DAY, B_care = D_tot * C_CARE, B_care_low = B_care * PRIVATE,
  B_tot  = B_med + B_care,
  B_long = D_long * (C_DAY + C_CARE), B_comp = D_comp * (C_DAY + C_CARE),
  e65_yr = e65_py / 3,
  B_per10m = B_tot / e65_yr * 1e5)

# 4) 부트스트랩
qs <- function(df) df %>% group_by(g80) %>% summarise(qi = wmean(imm, WEIGHT), qc = wmean(comp[imm == 1], WEIGHT[imm == 1]), .groups = "drop")
H <- d$serious; s <- d$s80
boot <- t(sapply(1:1000, function(b) {
  bd <- pt[sample.int(nrow(pt), replace = TRUE), ]
  r <- qs(bd); g <- function(v, a) r[[v]][r$g80 == a]; l <- los_params(bd)
  ni <- H * (s * g("qi", "80+") + (1 - s) * g("qi", "65-79"))
  nc <- H * (s * g("qi", "80+") * g("qc", "80+") + (1 - s) * g("qi", "65-79") * g("qc", "65-79"))
  c(long = sum(ni) * (l$imm0 - l$all) / 3, comp = sum(nc) * l$dcomp / 3)
}))
boot <- cbind(boot, tot = boot[, "long"] + boot[, "comp"])
ci <- function(v) quantile(v, c(.025, .975))
nat <- tibble(
  항목 = c("장기 입원 항", "합병증 추가 항(상한)", "입원일수 합계"),
  `입원일수(일/년)` = c(sum(d$D_long), sum(d$D_comp), sum(d$D_tot)),
  `하한` = c(ci(boot[, "long"])[1], ci(boot[, "comp"])[1], ci(boot[, "tot"])[1]),
  `상한` = c(ci(boot[, "long"])[2], ci(boot[, "comp"])[2], ci(boot[, "tot"])[2])) %>%
  mutate(`진료비(억원)` = `입원일수(일/년)` * C_DAY / 1e8, `간병비(억원)` = `입원일수(일/년)` * C_CARE / 1e8,
         `합계(억원)` = `입원일수(일/년)` * (C_DAY + C_CARE) / 1e8,
         `합계 하한(억원)` = 하한 * (C_DAY + C_CARE) / 1e8, `합계 상한(억원)` = 상한 * (C_DAY + C_CARE) / 1e8)
cat("\n전국 연간 (95% CI)\n"); print(nat %>% mutate(across(-항목, ~ round(.x, 1))), width = Inf)
cat(sprintf("간병비 하한(사적 간병률 59.9%% 반영): %.1f억 원\n", sum(d$B_care_low) / 1e8))

# 5) TVI 5분위별
q5 <- d %>% group_by(TVI_q5) %>% summarise(
  시군구 = n(), 입원일수 = sum(D_tot), 장기입원 = sum(B_long) / 1e8, 합병증추가 = sum(B_comp) / 1e8,
  진료비 = sum(B_med) / 1e8, 간병비 = sum(B_care) / 1e8, 합계 = sum(B_tot) / 1e8,
  고령10만명당_만원 = sum(B_tot) / sum(e65_yr) * 1e5 / 1e4, .groups = "drop") %>%
  mutate(전국대비 = 100 * 합계 / sum(합계))
cat("\nTVI 5분위별 (억 원/년)\n"); print(q5 %>% mutate(across(where(is.double), ~ round(.x, 1))), width = Inf)
cat("TVI와 고령 10만 명당 부담 순위상관:", round(cor(d$TVI, d$B_per10m, method = "spearman"), 3), "\n")
cat("\n총액 상위 5곳 (억 원/년)\n")
print(d %>% arrange(desc(B_tot)) %>% transmute(sido, sgg, TVI = round(TVI, 1), 합계 = round(B_tot / 1e8, 2)) %>% head(5))

# 6) 저장
write_excel_csv(d, file.path(OUT, "A5_부담.csv"))
write_xlsx(list(
  "전국 합계" = nat %>% mutate(across(-항목, ~ round(.x, 2))) %>% rename("입원일수 하한" = 하한, "입원일수 상한" = 상한),
  "단가" = bind_rows(cd %>% transmute("항목" = paste0("1일 진료비 ", k), "값(원)" = round(cday_k), "구성비 π" = round(pi, 4)),
                     tibble("항목" = c("가중평균 1일 진료비 c_day", "1일 간병비 c_care", "사적 간병률"),
                            "값(원)" = c(round(C_DAY), C_CARE, NA), "구성비 π" = c(NA, NA, PRIVATE))),
  "재원일수 모수" = tibble("모수" = c("생존 퇴원자 평균 재원일수", "합병증 없는 고위험군 평균 재원일수", "합병증 추가 재원일수(ΔLOS_comp)"),
                         "값(일)" = round(c(lp$all, lp$imm0, lp$dcomp), 2),
                         "95% 하한" = c(NA, NA, round(lp$dcomp - 1.96 * se, 2)), "95% 상한" = c(NA, NA, round(lp$dcomp + 1.96 * se, 2))),
  "TVI 5분위" = q5 %>% mutate(across(where(is.double), ~ round(.x, 2))) %>%
    rename("TVI 5분위" = TVI_q5, "입원일수(일/년)" = 입원일수, "장기입원 항(억)" = 장기입원, "합병증 추가 항(억)" = 합병증추가,
           "진료비(억)" = 진료비, "간병비(억)" = 간병비, "합계(억)" = 합계, "고령 10만명당(만원)" = 고령10만명당_만원, "전국 대비(%)" = 전국대비),
  "시군구별" = d %>% arrange(desc(B_tot)) %>% transmute(
    "시군구코드" = code, "시도" = sido, "시군구" = sgg, "TVI" = round(TVI, 2), "TVI 5분위" = TVI_q5,
    "고위험군(연)" = round(N_imm_yr, 1), "합병증(연)" = round(N_comp_yr, 1),
    "장기 입원일수(연)" = round(D_long, 1), "합병증 추가 입원일수(연)" = round(D_comp, 1),
    "진료비(만원)" = round(B_med / 1e4), "간병비(만원)" = round(B_care / 1e4), "간병비 하한(만원)" = round(B_care_low / 1e4),
    "합계(만원)" = round(B_tot / 1e4), "고령 10만명당(만원)" = round(B_per10m / 1e4))),
  file.path(OUT, "A5_부담.xlsx"))
cat("\n저장 완료: out/A5_부담.csv, out/A5_부담.xlsx\n")
