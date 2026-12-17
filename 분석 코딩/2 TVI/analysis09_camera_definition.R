# =====================================================================
# [민감도 분석] 단속장비 정의: 주정차 단속(단속구분 4)을 포함하면 결과가 달라지는가
# 입력 : out/A2_검증_데이터.csv (본 분석: 주정차 제외), out/05_단속카메라_주정차포함.csv
# 출력 : out/A9_장비정의민감도.xlsx (한글)
#  본 분석 = 속도·신호 단속 장비(단속구분 1, 2, 3, 1+02, 99) / 비교 = 주정차 포함 전체 장비
#  같은 식으로 I, 엔트로피 가중치, TVI를 다시 계산해 주요 결과를 비교한다
# =====================================================================
library(dplyr); library(readr); library(writexl)
OUT <- "out"
d0 <- read_csv(file.path(OUT, "A2_검증_데이터.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
ca <- read_csv(file.path(OUT, "05_단속카메라_주정차포함.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
norm <- function(x) (x - min(x)) / (max(x) - min(x))
z <- function(x) (x - mean(x)) / sd(x)
ent <- function(v) { r <- v / sum(v); r <- r[r > 0]; -sum(r * log(r)) / log(length(v)) }
calc <- function(d, cam) {
  nC <- norm(log1p(cam / d$road_km2)); nX <- norm(log1p(d$xwalk / d$road_km2))
  Iv <- 1 - (nC + nX) / 2; nE <- norm(d$E)   # 지역변수 이름을 데이터 열(I, TVI)과 다르게 둔다(dplyr 데이터 마스킹 방지)
  gE <- 1 - ent(nE); gI <- 1 - ent(Iv); wE <- gE / (gE + gI)
  Tv <- 100 * (wE * nE + (1 - wE) * Iv)
  d <- d %>% mutate(TVI_ = Tv, I_ = Iv, q5 = ntile(TVI_, 5), zT = z(TVI_), zD = z(log(dens)))
  g <- d %>% group_by(q5) %>% summarise(acc = sum(acc), death = sum(death), .groups = "drop")
  m2 <- MASS::glm.nb(death ~ zT + zD + offset(log(acc)), data = d)
  list(d = d, row = tibble(`장비 대수` = sum(cam), `가중치 w1(고령)` = wE, `가중치 w2(인프라)` = 1 - wE,
       `TVI-치사율 ρ` = cor(Tv, d$CFR, method = "spearman"), `인프라 부족도-인구밀도 ρ` = cor(Iv, log(d$dens), method = "spearman"),
       `치사율 Q1(%)` = 100 * g$death[1] / g$acc[1], `치사율 Q5(%)` = 100 * g$death[5] / g$acc[5],
       `치사율 비(Q5÷Q1)` = (g$death[5] / g$acc[5]) / (g$death[1] / g$acc[1]),
       `TVI IRR(밀도 통제)` = exp(coef(m2)[2]), `p(밀도 통제)` = summary(m2)$coef[2, 4]))
}
a <- calc(d0, d0$cam)
b <- calc(d0, ca$cam_all[match(d0$code, ca$code)])
top <- function(v) d0$code[rank(-v, ties.method = "first") <= 46]
res <- bind_rows(a$row %>% mutate(정의 = "본 분석: 속도·신호 단속 장비", .before = 1),
                 b$row %>% mutate(정의 = "민감도: 주정차 단속 포함 전체", .before = 1)) %>%
  mutate(`TVI 상위 46곳 중 본 분석과 일치` = c(46, length(intersect(top(a$d$TVI_), top(b$d$TVI_)))),
         `TVI 순위상관(본 분석 대비)` = c(1, cor(a$d$TVI_, b$d$TVI_, method = "spearman")))
print(res %>% mutate(across(where(is.double), ~ round(.x, 4))), width = Inf)
write_xlsx(list("장비 정의 민감도" = res %>% mutate(across(where(is.double), ~ round(.x, 4)))), file.path(OUT, "A9_장비정의민감도.xlsx"))
cat("\n저장 완료: out/A9_장비정의민감도.xlsx\n")
