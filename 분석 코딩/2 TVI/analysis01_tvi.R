# =====================================================================
# [본 분석 1단계] 고령 노출도(E) · 안전 인프라 부족도(I) · 엔트로피 가중치 · TVI
# 입력 : out/07_시군구_통합.csv  (전처리 7단계 결과, 229개 시군구)
# 출력 : out/A1_TVI.csv (분석용) / out/A1_TVI.xlsx (보기용, 한글 열 이름)
#
#  E_i  = 65세 이상 인년 / 총인구 인년 × 100
#  I_i  = 1 − ½ [ Norm( ln(1 + C_i/R_i) ) + Norm( ln(1 + X_i/R_i) ) ]
#         C: 단속장비 수, X: 횡단보도 수, R: 도로면적(㎢)
#  TVI_i = 100 × [ w1·Norm(E_i) + w2·I_i ]
#  가중치 w: 엔트로피 가중치법 (8차 보고서 3.1 ④의 식)
#     z_im = 정규화한 지표값 (m=1: Norm(E), m=2: I)
#     r_im = z_im / Σ_i z_im
#     e_m  = −(1/ln n) Σ_i r_im ln r_im          (r=0이면 0·ln0 = 0으로 둠)
#     g_m  = 1 − e_m,   w_m = g_m / (g_1 + g_2)
# 패키지: dplyr, readr, writexl
# =====================================================================
library(dplyr)
library(readr)
library(writexl)

OUT <- "out"
d <- read_csv(file.path(OUT, "07_시군구_통합.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
n <- nrow(d)
cat("시군구 수:", n, "\n")

norm <- function(x) (x - min(x)) / (max(x) - min(x))      # Min-Max 정규화 (0~1)

# 1) 고령 노출도 E
d <- d %>% mutate(E = 100 * e65_py / tot_py)
cat("\n[E] 고령 인구 비율(%)\n"); print(summary(d$E))

# 2) 안전 인프라 부족도 I
d <- d %>% mutate(
  cam_dens = cam / road_km2,                    # 도로 1㎢당 단속장비
  xw_dens  = xwalk / road_km2,                  # 도로 1㎢당 횡단보도
  nC = norm(log1p(cam_dens)),                   # log1p(x) = ln(1 + x) : 0대(울릉군)도 계산 가능
  nX = norm(log1p(xw_dens)),
  I  = 1 - (nC + nX) / 2)
cat("\n[I] 안전 인프라 부족도(0~1)\n"); print(summary(d$I))
cat("단속장비 밀도와 횡단보도 밀도의 순위상관:",
    round(cor(d$cam_dens, d$xw_dens, method = "spearman"), 3), "\n")

# 3) 엔트로피 가중치
entropy_w <- function(Z) {                     # Z: 시군구 × 지표 행렬(정규화한 값)
  R <- sweep(Z, 2, colSums(Z), "/")            # r_im
  e <- -colSums(ifelse(R > 0, R * log(R), 0)) / log(nrow(Z))
  g <- 1 - e
  list(e = e, g = g, w = g / sum(g))
}
Z  <- cbind(E = norm(d$E), I = d$I)
ew <- entropy_w(Z)
cat("\n[엔트로피 가중치]\n")
print(round(rbind("엔트로피 e" = ew$e, "다양성 g" = ew$g, "가중치 w" = ew$w), 4))
w1 <- unname(ew$w["E"]); w2 <- unname(ew$w["I"])

# 4) TVI (주 분석: 엔트로피 가중치 / 비교: 동일 가중치 0.5·0.5)
d <- d %>% mutate(
  nE      = norm(E),
  TVI     = 100 * (w1 * nE + w2 * I),
  TVI_eq  = 100 * (0.5 * nE + 0.5 * I),
  TVI_q5  = ntile(TVI, 5))                      # 5분위 (1: 낮음 ~ 5: 높음)
cat("\n[TVI] 엔트로피 가중\n"); print(summary(d$TVI))
cat("엔트로피 가중 vs 동일 가중: 순위상관", round(cor(d$TVI, d$TVI_eq, method = "spearman"), 3),
    "| 상위 20%(46곳) 일치", length(intersect(d$code[rank(-d$TVI) <= 46], d$code[rank(-d$TVI_eq) <= 46])), "곳\n")

cat("\nTVI 상위 10곳\n")
print(d %>% arrange(desc(TVI)) %>% select(sido, sgg, E, cam, xwalk, road_km2, I, TVI) %>%
        mutate(across(c(E, I, TVI, road_km2), ~ round(.x, 2))) %>% head(10))
cat("\nTVI 하위 10곳\n")
print(d %>% arrange(TVI) %>% select(sido, sgg, E, cam, xwalk, road_km2, I, TVI) %>%
        mutate(across(c(E, I, TVI, road_km2), ~ round(.x, 2))) %>% head(10))
cat("\n5분위별 평균\n")
print(d %>% group_by(TVI_q5) %>%
        summarise(시군구 = n(), TVI = mean(TVI), E = mean(E), I = mean(I),
                  단속장비밀도 = median(cam_dens), 횡단보도밀도 = median(xw_dens)) %>%
        mutate(across(-c(TVI_q5, 시군구), ~ round(.x, 2))))

# 5) 저장
write_excel_csv(d, file.path(OUT, "A1_TVI.csv"))
kor <- d %>% arrange(desc(TVI)) %>% transmute(
  "순위" = row_number(), "시군구코드" = code, "시도" = sido, "시군구" = sgg,
  "65세이상 비율 E(%)" = round(E, 2), "정규화 E" = round(nE, 4),
  "단속장비(대)" = cam, "횡단보도(개)" = xwalk, "도로면적(㎢)" = round(road_km2, 3),
  "도로 1㎢당 단속장비" = round(cam_dens, 2), "도로 1㎢당 횡단보도" = round(xw_dens, 1),
  "인프라 부족도 I" = round(I, 4),
  "TVI(엔트로피 가중)" = round(TVI, 2), "TVI(동일 가중)" = round(TVI_eq, 2), "TVI 5분위" = TVI_q5)
wtab <- tibble("지표" = c("고령 인구 비율(정규화)", "안전 인프라 부족도"),
               "엔트로피 e" = round(ew$e, 6), "다양성 계수 g" = round(ew$g, 6), "가중치 w" = round(ew$w, 6))
write_xlsx(list("TVI" = kor, "엔트로피 가중치" = wtab), file.path(OUT, "A1_TVI.xlsx"))
cat("\n저장 완료: out/A1_TVI.csv, out/A1_TVI.xlsx\n")
