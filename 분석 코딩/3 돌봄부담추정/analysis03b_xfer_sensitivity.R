# =====================================================================
# [보충] 고위험군 정의에서 '이송·회송'을 빼면 결과가 얼마나 바뀌는가
# 입력 : out/A3_NHDS_환자.csv, out/A4_규모.csv, out/A3_theta.csv
# 출력 : out/A3b_이송민감도.xlsx (한글)
#  기본 정의 : 핵심 상병 & (재원 21일 이상 | 이송·회송)
#  대안 정의 : 핵심 상병 & 재원 21일 이상   (이송만으로 들어온 환자 제외)
# =====================================================================
library(dplyr); library(readr); library(writexl)
OUT <- "out"
L <- read_csv(file.path(OUT, "A3_NHDS_환자.csv"), show_col_types = FALSE)
d <- read_csv(file.path(OUT, "A4_규모.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
w <- function(x, wt) 100 * sum(x * wt) / sum(wt)

# 1) 핵심 상병 환자를 어떤 조건으로 고위험군에 들어왔는지 나눠 보기
C <- L %>% filter(core == 1) %>%
  mutate(경로 = case_when(los21 == 1 & xfer == 1 ~ "21일 이상 + 이송",
                          los21 == 1 ~ "21일 이상만",
                          xfer == 1 ~ "이송만(21일 미만)",
                          TRUE ~ "고위험군 아님"))
path <- C %>% group_by(경로) %>% summarise(환자 = n(), 가중비중 = 100 * sum(WEIGHT) / sum(C$WEIGHT),
                                         재원중앙값 = median(los), 합병증 = w(comp, WEIGHT), .groups = "drop")
cat("핵심 상병 환자의 고위험군 진입 경로\n"); print(path %>% mutate(across(where(is.double), ~ round(.x, 1))))
cat("이송 유형(2 타병원 이송 / 3 의뢰병원 회송):\n"); print(table(C$경로, C$DISPO))

# 2) 대안 정의로 비율·규모 다시 계산
rate <- function(df, flag) df %>% mutate(imm_x = flag) %>% group_by(g80) %>% summarise(
  q_imm = sum(imm_x * WEIGHT) / sum(WEIGHT), q_comp = sum((comp * WEIGHT)[imm_x == 1]) / sum(WEIGHT[imm_x == 1]), .groups = "drop")
base <- rate(L, L$imm); alt <- rate(L, as.integer(L$core == 1 & L$los21 == 1))
N <- function(r) { g <- function(v, a) r[[v]][r$g80 == a]
  c(N_imm = sum(d$serious * (d$s80 * g("q_imm", "80+") + (1 - d$s80) * g("q_imm", "65-79"))) / 3,
    N_comp = sum(d$serious * (d$s80 * g("q_imm", "80+") * g("q_comp", "80+") + (1 - d$s80) * g("q_imm", "65-79") * g("q_comp", "65-79"))) / 3) }
cmp <- bind_rows(base %>% mutate(정의 = "기본: 21일 이상 또는 이송"), alt %>% mutate(정의 = "대안: 21일 이상만")) %>%
  mutate(across(c(q_imm, q_comp), ~ 100 * .x))
cat("\n정의별 비율(%)\n"); print(cmp %>% mutate(across(where(is.double), ~ round(.x, 1))))
nn <- rbind("기본: 21일 이상 또는 이송" = N(base), "대안: 21일 이상만" = N(alt))
cat("\n전국 연평균 규모\n"); print(round(nn))

write_xlsx(list("진입 경로" = path %>% rename("경로" = 경로, "환자 수" = 환자, "가중 비중(%)" = 가중비중,
                                              "재원일수 중앙값" = 재원중앙값, "합병증(%)" = 합병증),
                "정의별 비율" = cmp %>% rename("연령군" = g80, "고위험군 비율(%)" = q_imm, "고위험군 내 합병증(%)" = q_comp),
                "정의별 규모" = tibble("정의" = rownames(nn), "고위험군(연)" = round(nn[, 1]), "합병증(연)" = round(nn[, 2]))),
           file.path(OUT, "A3b_이송민감도.xlsx"))
