# =====================================================================
# [본 분석 3단계] 퇴원손상심층조사: 대상자 추출 → 상병 분류 검증 → 고위험군·합병증 비율
# 입력 : data/질병관리청_퇴원손상심층조사/SPSS_NHDS23.SAV, NHDS24.SAV, NHDS25.sav
#          (23·24는 한글 변수명, 25는 영어 변수명 → 아래에서 통일)
#        out/02_인구.csv (θ 계산용 80세 이상 비중)
# 출력 : out/A3_NHDS_환자.csv (분석 대상 환자 자료) / out/A3_NHDS.xlsx (한글 결과표)
#
# 대상      : 만 65세 이상 + 손상외인코드1이 V01~V09(보행자 교통사고)
# 상병 분류 : 주진단코드로 핵심 / 보조 / 제외 (보고서 Table 3-2)
#             핵심 S14, S72, S32, S22, S06(S06.0 뇌진탕 제외), S82(S82.5·.6·.8 제외)
#             보조 S12, S92, S42, S02, S82.5·.6·.8
# 2차 합병증: 기타진단코드1~20 중 하나라도 J12~J18 폐렴, J69 흡인성 폐렴, L89 욕창,
#             I80 정맥염·혈전정맥염, I82 기타 정맥 혈전증, I26 폐색전증, N39.0 요로감염, F05 섬망
# 고위험군  : 생존 퇴원 + 핵심 상병 + (재원 21일 이상 또는 타 의료기관 이송·원 병원 회송)
# 비율      : 표본가중치(WEIGHT) 가중 평균, 95% CI는 환자 재표본 부트스트랩 1,000회
# 패키지: haven, dplyr, readr, stringr, stringi, tidyr, writexl
# =====================================================================
library(haven)
library(dplyr)
library(readr)
library(stringr)
library(stringi)
library(tidyr)
library(writexl)

DATA <- "data"
OUT  <- "out"
set.seed(2026)

# 1) 파일 찾기 + 변수 이름 통일
dirs <- list.dirs(DATA, recursive = FALSE)
nh_dir <- dirs[str_detect(stri_trans_nfc(basename(dirs)), "퇴원손상")][1]
files <- list.files(nh_dir, pattern = "\\.sav$", ignore.case = TRUE, full.names = TRUE)
yr_of <- c("23" = 2022, "24" = 2023, "25" = 2024)              # 파일 번호(공표연도) → 퇴원연도
cat("퇴원손상심층조사 파일:", basename(files), "\n")

STD <- list(age = c("만나이", "AGE", "age"), ADMDATE = c("입원일", "ADMDATE"), DISDATE = c("퇴원일", "DISDATE"),
            PRIDIA = c("주진단코드", "PRIDIA"), DISPO = c("퇴원후향방", "DISPO"), WEIGHT = c("가중치", "WEIGHT"),
            INJDIA1 = c("손상외인코드1", "INJDIA1"))
for (i in 1:20) STD[[paste0("ADD", i)]] <- c(paste0("기타진단코드", i), paste0("ADDDIA", i))

read_one <- function(f) {
  x <- read_sav(f)
  names(x) <- stri_trans_nfc(names(x))
  pick <- sapply(STD, function(cands) { h <- cands[cands %in% names(x)]; if (length(h)) h[1] else NA })
  if (any(is.na(pick))) stop("변수 없음: ", paste(names(pick)[is.na(pick)], collapse = ", "))
  x <- x[, pick]; names(x) <- names(STD)
  x %>% mutate(across(everything(), ~ as.character(zap_labels(.x))),
               year = yr_of[str_extract(basename(f), "\\d{2}(?=\\.)")])
}
raw <- bind_rows(lapply(files, read_one))
cat("전체 퇴원 환자:", nrow(raw), "명 (연도별", paste(table(raw$year), collapse = " / "), ")\n")

# 2) 대상자: 65세 이상 + 보행자 교통사고(V01~V09)
cl <- function(s) toupper(str_trim(str_remove_all(coalesce(s, ""), "\\.")))
N <- raw %>%
  mutate(age = as.numeric(age), ext = cl(INJDIA1), WEIGHT = as.numeric(WEIGHT),
         DISPO = str_remove(DISPO, "\\.0$")) %>%
  filter(age >= 65, str_detect(ext, "^V0[1-9]"))
cat("대상(65세 이상 보행자):", nrow(N), "명 | 가중 합계:", round(sum(N$WEIGHT)), "명\n")

# 3) 변수 만들기
cls_fun <- function(c) {
  t3 <- substr(c, 1, 3); d4 <- substr(c, 4, 4)
  case_when(t3 %in% c("S14", "S72", "S32", "S22") ~ "핵심",
            t3 == "S06" & d4 != "" & d4 != "0" ~ "핵심",
            t3 == "S82" & d4 %in% c("5", "6", "8") ~ "보조",
            t3 == "S82" ~ "핵심",
            t3 %in% c("S12", "S92", "S42", "S02") ~ "보조",
            TRUE ~ "제외")
}
COMP <- "^(J1[2-8]|J69|L89|I80|I82|I26|N390|F05)"
ymd8 <- function(s) as.Date(substr(s, 1, 8), "%Y%m%d")
N <- N %>% mutate(
  dx    = cl(PRIDIA),
  cls   = cls_fun(dx),
  core  = as.integer(cls == "핵심"),
  comp  = as.integer(rowSums(across(ADD1:ADD20, ~ str_detect(cl(.x), COMP))) > 0),
  los   = as.numeric(ymd8(DISDATE) - ymd8(ADMDATE)),
  los21 = as.integer(los >= 21),
  xfer  = as.integer(DISPO %in% c("2", "3")),                  # 2 타병원 이송, 3 의뢰병원 회송
  alive = as.integer(DISPO != "5"),                            # 5 사망퇴원
  g80   = if_else(age >= 80, "80+", "65-79"))
cat("재원일수 결측:", sum(is.na(N$los)), "| 80세 이상:", sum(N$g80 == "80+"), "명\n")

wpct <- function(x, w) 100 * sum(x * w) / sum(w)
cat("\n퇴원 후 향방(가중 %): 1 귀가, 2 타병원 이송, 3 의뢰병원 회송, 5 사망 …\n")
print(N %>% group_by(DISPO) %>% summarise(n = n(), 가중비율 = round(100 * sum(WEIGHT) / sum(N$WEIGHT), 1)))

# 4) 3.2.5 분류 타당성 (생존 퇴원자)
L <- N %>% filter(alive == 1)
val <- L %>% group_by(cls) %>% summarise(
  n = n(), 비중 = 100 * sum(WEIGHT) / sum(L$WEIGHT), 재원중앙값 = median(los, na.rm = TRUE),
  `21일이상` = wpct(los21, WEIGHT), 이송회송 = wpct(xfer, WEIGHT), 합병증 = wpct(comp, WEIGHT), .groups = "drop") %>%
  arrange(match(cls, c("핵심", "보조", "제외")))
kw <- kruskal.test(los ~ factor(cls), data = L)
cat("\n[3.2.5] 상병 분류별 (생존 퇴원", nrow(L), "명)\n"); print(val %>% mutate(across(where(is.double), ~ round(.x, 1))))
cat("재원일수 Kruskal-Wallis p =", signif(kw$p.value, 3), "\n")

# 5) 고위험군·합병증 비율 (연령군별) + 부트스트랩 95% CI
L <- L %>% mutate(imm = as.integer(core == 1 & (los21 == 1 | xfer == 1)))
rates <- function(df) df %>% group_by(g80) %>% summarise(
  q_imm  = sum(imm * WEIGHT) / sum(WEIGHT),
  q_comp = sum((comp * WEIGHT)[imm == 1]) / sum(WEIGHT[imm == 1]), .groups = "drop")
est <- rates(L)
B <- 1000
boot <- bind_rows(lapply(1:B, function(b) rates(L[sample.int(nrow(L), replace = TRUE), ]) %>% mutate(b = b)))
ci <- boot %>% group_by(g80) %>% summarise(across(c(q_imm, q_comp), list(lo = ~ quantile(.x, .025), hi = ~ quantile(.x, .975))))
qtab <- est %>% left_join(ci, by = "g80") %>%
  left_join(L %>% group_by(g80) %>% summarise(n = n(), n_imm = sum(imm), n_comp = sum(comp[imm == 1])), by = "g80")
cat("\n[3.3] 고위험군 비율 q_imm, 고위험군 내 합병증 비율 q_comp (가중, 95% CI)\n")
print(qtab %>% mutate(across(starts_with("q_"), ~ round(100 * .x, 1))))

# 6) 표 3-3
t33 <- L %>% group_by(g80) %>% summarise(
  "생존 퇴원자(명)"          = as.character(n()),
  "핵심 상병군 비율"          = sprintf("%.1f%% (%d)", wpct(core, WEIGHT), sum(core)),
  "q_imm"                    = sprintf("%.1f%% (%d)", wpct(imm, WEIGHT), sum(imm)),
  "q_comp"                   = sprintf("%.1f%% (%d)", wpct(comp[imm == 1], WEIGHT[imm == 1]), sum(comp[imm == 1])),
  "(참고) 고위험군 외 합병증" = sprintf("%.1f%% (%d)", wpct(comp[imm == 0], WEIGHT[imm == 0]), sum(comp[imm == 0])))
cat("\n표 3-3 (가중 %, 괄호는 비가중 n)\n"); print(t(t33))

# 7) θ: 80세 이상의 상대위험(오즈비)
pop <- read_csv(file.path(OUT, "02_인구.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
q80  <- sum(N$WEIGHT[N$g80 == "80+"]) / sum(N$WEIGHT)      # 환자 중 80세 이상 비중
pbar <- sum(pop$e80_py) / sum(pop$e65_py)                   # 인구 중 80세 이상 비중
theta <- (q80 / (1 - q80)) / (pbar / (1 - pbar))
cat(sprintf("\nθ = (%.3f / %.3f) / (%.3f / %.3f) = %.2f\n", q80, 1 - q80, pbar, 1 - pbar, theta))

# 8) 보조 분석: 재원일수 구간별 합병증, 재원일수 기준 민감도, 고위험군 주진단 구성비 π_k
band <- L %>% filter(core == 1) %>%
  mutate(구간 = cut(los, c(-1, 13, 20, 27, Inf), labels = c("<14", "14-20", "21-27", "28+"))) %>%
  group_by(구간) %>% summarise(n = n(), 합병증 = wpct(comp, WEIGHT), .groups = "drop")
cat("\n핵심 상병군 재원일수 구간별 합병증(%)\n"); print(band %>% mutate(합병증 = round(합병증, 1)))
sens <- bind_rows(lapply(c(14, 21, 28, 30), function(cut) L %>%
  mutate(imm_c = as.integer(core == 1 & (los >= cut | xfer == 1))) %>%
  group_by(g80) %>% summarise(기준일 = cut, q_imm = wpct(imm_c, WEIGHT),
                              q_comp = wpct(comp[imm_c == 1], WEIGHT[imm_c == 1]), .groups = "drop")))
cat("\n재원일수 기준 민감도(%)\n"); print(sens %>% mutate(across(c(q_imm, q_comp), ~ round(.x, 1))) %>% arrange(기준일, g80))
pik <- L %>% filter(imm == 1) %>% mutate(k = substr(dx, 1, 3)) %>%
  group_by(k) %>% summarise(n = n(), pi = sum(WEIGHT), .groups = "drop") %>% mutate(pi = pi / sum(pi)) %>% arrange(desc(pi))
cat("\n고위험군 주진단 구성비 π_k\n"); print(pik %>% mutate(pi = round(pi, 3)))

# 9) 저장
write_excel_csv(L, file.path(OUT, "A3_NHDS_환자.csv"))
write_excel_csv(tibble(theta = theta, q80 = q80, pbar = pbar), file.path(OUT, "A3_theta.csv"))
write_excel_csv(qtab, file.path(OUT, "A3_비율.csv"))
write_excel_csv(pik, file.path(OUT, "A3_pi_k.csv"))
write_xlsx(list(
  "3.2.5 분류타당성" = val %>% rename("분류" = cls, "환자 수" = n, "가중 비중(%)" = 비중, "재원일수 중앙값" = 재원중앙값,
                                    "21일 이상(%)" = `21일이상`, "이송·회송(%)" = 이송회송, "합병증(%)" = 합병증),
  "3.3 비율" = qtab %>% transmute("연령군" = g80, "생존 퇴원자" = n,
                                  "고위험군 비율(%)" = 100 * q_imm, "하한" = 100 * q_imm_lo, "상한" = 100 * q_imm_hi, "고위험군(명)" = n_imm,
                                  "고위험군 내 합병증(%)" = 100 * q_comp, "하한 " = 100 * q_comp_lo, "상한 " = 100 * q_comp_hi, "합병증(명)" = n_comp),
  "표 3-3" = t33 %>% rename("연령군" = g80),
  "θ" = tibble("환자 중 80세 이상 비중" = q80, "인구 중 80세 이상 비중" = pbar, "θ(오즈비)" = theta),
  "재원구간별 합병증" = band %>% rename("재원일수 구간" = 구간, "환자 수" = n, "합병증(%)" = 합병증),
  "재원기준 민감도" = sens %>% rename("연령군" = g80, "기준 재원일수" = 기준일, "고위험군 비율(%)" = q_imm, "고위험군 내 합병증(%)" = q_comp),
  "π_k" = pik %>% rename("주진단 상병" = k, "환자 수" = n, "구성비" = pi)),
  file.path(OUT, "A3_NHDS.xlsx"))
cat("\n저장 완료: out/A3_NHDS.xlsx, A3_NHDS_환자.csv, A3_theta.csv, A3_비율.csv, A3_pi_k.csv\n")
