# =====================================================================
# [전처리 2단계] 주민등록 인구 → 2022~2024년 인년(person-years) 합계
# 입력 : data/행정동별 연령별 인구현황 22~24/*.csv  (시도별 16개, CP949)
#        out/01_시군구_기준목록.csv                 (1단계 결과)
# 출력 : out/02_인구.csv   (code, sido, sgg, tot_py, e65_py, e80_py, tot24, e65_24, e80_24,
#                           tot_2022~2024, e65_2022~2024, e80_2022~2024)
# 핵심 : ① 연도마다 바뀐 코드 맞추기 (강원 42→51, 전북 45→52, 군위 47720→27720)
#        ② 일반구 행은 시 코드로 바꾸되, 시 합계행이 있으면 합계행만 사용(중복 방지)
#        ③ 각 연도 12월 말 인구를 3년 더해 '인년'으로 사용
# =====================================================================
library(dplyr)
library(readr)
library(stringr)
library(tidyr)
library(stringi)
library(writexl)

DATA <- "data"
OUT  <- "out"
base <- read_csv(file.path(OUT, "01_시군구_기준목록.csv"), col_types = cols(code = "c"))
codeset <- base$code

# 1) 시도별 CSV 16개 읽기 (모든 열을 문자로 읽고, 쉼표 뺀 뒤 숫자로 바꿈)
#    맥은 한글 폴더 이름을 자모 분리(NFD)로 저장하므로, 이름을 NFC로 바꾼 뒤 찾는다
dirs <- list.dirs(DATA, recursive = FALSE)
pop_dir <- dirs[str_detect(stri_trans_nfc(basename(dirs)), "인구현황")][1]
cat("인구 폴더:", pop_dir, "\n")
files <- list.files(pop_dir, pattern = "\\.csv$", full.names = TRUE)
cat("인구 파일 수:", length(files), "\n")
stopifnot(length(files) == 16)                                     # 16개가 아니면 여기서 멈춤
raw <- bind_rows(lapply(files, function(f)
  read_csv(f, locale = locale(encoding = "CP949"), col_types = cols(.default = "c"))))
names(raw) <- stri_trans_nfc(names(raw))                           # 열 이름도 NFC로 통일
names(raw)[1] <- "행정구역"
cat("전체 행 수:", nrow(raw), "\n")

# 2) 행정기관코드(10자리) → 앞 5자리 시군구 코드
raw <- raw %>%
  mutate(adm = str_match(행정구역, "\\((\\d{10})\\)")[, 2],
         c5  = substr(adm, 1, 5)) %>%
  filter(substr(adm, 3, 5) != "000")                               # 시도 합계행 제외

# 3) 코드 맞추기
rmap <- function(c) {
  c <- if_else(substr(c, 1, 2) == "42", paste0("51", substr(c, 3, 5)), c)   # 강원도 → 강원특별자치도
  c <- if_else(substr(c, 1, 2) == "45", paste0("52", substr(c, 3, 5)), c)   # 전라북도 → 전북특별자치도
  if_else(c == "47720", "27720", c)                                          # 경북 군위군 → 대구 군위군
}
raw <- raw %>%
  mutate(c_new = rmap(c5),
         code  = case_when(c_new %in% codeset ~ c_new,                        # 그대로 맞음
                           paste0(substr(c_new, 1, 4), "0") %in% codeset ~ paste0(substr(c_new, 1, 4), "0"),  # 일반구 → 시
                           TRUE ~ NA_character_),
         is_total = (c_new == code))                                          # 시 합계행 또는 일반 시군구행
cat("기준목록에 없는 코드:", sum(is.na(raw$code)), "행\n")
print(raw %>% filter(is.na(code)) %>% distinct(행정구역) %>% head(20))

# 4) 넓은 표 → 연도별 총인구·65+·80+ (숫자 변환)
num <- function(x) as.numeric(str_replace_all(x, ",", ""))
ages65 <- c("65~69세","70~74세","75~79세","80~84세","85~89세","90~94세","95~99세","100세 이상")
ages80 <- c("80~84세","85~89세","90~94세","95~99세","100세 이상")
long <- bind_rows(lapply(2022:2024, function(y) {
  col <- function(a) paste0(y, "년_계_", a)
  raw %>% transmute(y = y, code, is_total,
                    tot = num(.data[[col("총인구수")]]),
                    e65 = rowSums(across(all_of(col(ages65)), num)),
                    e80 = rowSums(across(all_of(col(ages80)), num)))
})) %>% filter(!is.na(code))

# 5) 같은 연도·시군구에 합계행이 있으면 합계행만 남기기 (수원시 + 장안구… 이중 집계 방지)
long <- long %>%
  group_by(y, code) %>%
  filter(!any(is_total) | is_total) %>%
  ungroup()

# 6) 연도별 합계 → 3년 인년 합계
pop_y <- long %>% group_by(code, y) %>% summarise(across(c(tot, e65, e80), sum), .groups = "drop")
pop <- pop_y %>%
  pivot_wider(names_from = y, values_from = c(tot, e65, e80)) %>%
  mutate(tot_py = tot_2022 + tot_2023 + tot_2024,
         e65_py = e65_2022 + e65_2023 + e65_2024,
         e80_py = e80_2022 + e80_2023 + e80_2024,
         tot24 = tot_2024, e65_24 = e65_2024, e80_24 = e80_2024)
pop <- base %>% select(code, sido, sgg) %>% left_join(pop, by = "code")

# 7) 점검
cat("\n시군구 수:", nrow(pop), "| 인구 결측:", sum(is.na(pop$e65_py)), "| 0명:", sum(pop$tot_py == 0, na.rm = TRUE), "\n")
cat("전국 총인구(2024):", format(sum(pop$tot24), big.mark = ","),
    "| 65+:", format(sum(pop$e65_24), big.mark = ","),
    sprintf("(%.1f%%)", 100 * sum(pop$e65_24) / sum(pop$tot24)), "\n")
print(pop %>% filter(sgg %in% c("수원시", "군위군", "춘천시", "전주시", "부천시", "종로구")) %>%
        select(code, sido, sgg, tot_2022, tot_2023, tot_2024, e65_py))
# 연도 간 급변(30% 이상) 시군구 = 코드 맞추기 실패 신호
jump <- pop %>% filter(abs(tot_2024 / tot_2022 - 1) > 0.3 | abs(tot_2023 / tot_2022 - 1) > 0.3)
cat("연도 간 30% 이상 변한 시군구:", nrow(jump), "\n"); print(jump %>% select(code, sido, sgg, tot_2022, tot_2023, tot_2024))

write_excel_csv(pop, file.path(OUT, "02_인구.csv"))                # 분석용: 영어 열 이름(다음 단계가 읽음)
kor <- pop %>%
  select(code, sido, sgg, tot_2022, tot_2023, tot_2024, e65_2022, e65_2023, e65_2024,
         e80_2022, e80_2023, e80_2024, tot_py, e65_py, e80_py) %>%
  rename("시군구코드" = code, "시도" = sido, "시군구" = sgg,
         "총인구_2022" = tot_2022, "총인구_2023" = tot_2023, "총인구_2024" = tot_2024,
         "65세이상_2022" = e65_2022, "65세이상_2023" = e65_2023, "65세이상_2024" = e65_2024,
         "80세이상_2022" = e80_2022, "80세이상_2023" = e80_2023, "80세이상_2024" = e80_2024,
         "총인구 인년(3년 합)" = tot_py, "65세이상 인년(3년 합)" = e65_py, "80세이상 인년(3년 합)" = e80_py)
write_xlsx(list("02_인구" = kor), file.path(OUT, "02_인구.xlsx"))   # 보기용: 한글 열 이름
cat("\n저장 완료: out/02_인구.csv, out/02_인구.xlsx\n")
