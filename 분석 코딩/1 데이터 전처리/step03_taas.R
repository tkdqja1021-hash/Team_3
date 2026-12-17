# =====================================================================
# [전처리 3단계] TAAS 보행노인 교통사고 → 시군구별 사고·사망·부상·중상자 (2022~2024)
# 입력 : data/TAAS_보행노인_교통사고통계_2022-2024.xlsx
#        out/01_시군구_기준목록.csv  (1단계 결과)
# 출력 : out/03_사고.csv   (분석용, 영어 열 이름)
#        out/03_사고.xlsx  (보기용, 한글 열 이름)
# 핵심 : TAAS는 시도를 '서울', '경기'처럼 줄여 쓰고 시군구 이름만 준다 → 이름으로 시군구코드를 찾는다
#        ① 시도 약칭 → 정식 명칭     ② '부산 진구' → '부산진구'
#        ③ 군위군: 2022년은 경북, 2023년부터 대구 → 둘 다 대구 군위군(27720)으로 합산
#        ④ 세종: 시도 '세종' + 시군구 '세종시' → 세종특별자치시 세종시(36110)
# 패키지: install.packages(c("readxl", "dplyr", "readr", "stringr", "stringi", "tidyr", "writexl"))
# =====================================================================
library(readxl)
library(dplyr)
library(readr)
library(stringr)
library(stringi)
library(tidyr)
library(writexl)

DATA <- "data"
OUT  <- "out"
base <- read_csv(file.path(OUT, "01_시군구_기준목록.csv"), col_types = cols(code = "c"))

# 1) TAAS 파일 찾기 (맥 한글 파일 이름 대비: NFC로 바꿔서 찾음)
fs <- list.files(DATA, full.names = TRUE)
f_taas <- fs[str_detect(stri_trans_nfc(basename(fs)), "TAAS")][1]
cat("TAAS 파일:", f_taas, "\n")

t <- read_excel(f_taas, col_types = "text")
names(t) <- c("sido", "sgg", "item", "total", "y2022", "y2023", "y2024")
t <- t %>%
  mutate(across(everything(), ~ stri_trans_nfc(str_trim(.x))),
         across(c(total, y2022, y2023, y2024), as.numeric)) %>%
  filter(!is.na(item))                                   # 맨 아래 '주1) 주2)' 설명 줄 제거
cat("자료 행 수:", nrow(t), "| 항목:", paste(unique(t$item), collapse = ", "), "\n")

# 2) 전국·시도 합계행 따로 보관(검산용) 후 제외
tot_nat <- t %>% filter(sido == "합계")
t <- t %>% filter(sido != "합계", sgg != "합계")

# 3) 이름 → 시군구코드
SHORT <- c("서울"="서울특별시","부산"="부산광역시","대구"="대구광역시","인천"="인천광역시",
           "광주"="광주광역시","대전"="대전광역시","울산"="울산광역시","세종"="세종특별자치시",
           "경기"="경기도","강원"="강원특별자치도","충북"="충청북도","충남"="충청남도",
           "전북"="전북특별자치도","전남"="전라남도","경북"="경상북도","경남"="경상남도",
           "제주"="제주특별자치도")
t <- t %>%
  mutate(sido_full = unname(SHORT[sido]),
         sgg_fix = str_replace_all(sgg, " ", ""),
         sgg_fix = case_when(sido == "부산" & sgg_fix == "진구" ~ "부산진구",
                             TRUE ~ sgg_fix),
         sido_full = if_else(sgg_fix == "군위군", "대구광역시", sido_full))      # 경북 군위 → 대구 군위
key <- base %>% mutate(sgg = stri_trans_nfc(sgg), sido = stri_trans_nfc(sido)) %>% select(code, sido, sgg)
t <- t %>% left_join(key, by = c("sido_full" = "sido", "sgg_fix" = "sgg"))

miss <- t %>% filter(is.na(code)) %>% distinct(sido, sgg)
cat("기준목록과 안 맞는 이름:", nrow(miss), "개\n"); print(miss)

# 4) 항목 이름 정리: '사고[건]' → acc, '사망[명]' → death, '부상[명]' → inj, '(중상자[명])' → serious
t <- t %>% mutate(item = case_when(str_detect(item, "사고") ~ "acc",
                                   str_detect(item, "사망") ~ "death",
                                   str_detect(item, "중상") ~ "serious",
                                   str_detect(item, "부상") ~ "inj"))

# 5) 시군구별로 합치기 (군위군은 대구·경북 두 줄이 여기서 합쳐짐)
acc <- t %>%
  filter(!is.na(code)) %>%
  group_by(code, item) %>%
  summarise(across(c(total, y2022, y2023, y2024), sum), .groups = "drop") %>%
  pivot_wider(names_from = item, values_from = c(total, y2022, y2023, y2024), names_glue = "{item}_{.value}") %>%
  rename_with(~ str_replace(.x, "_total$", ""))         # 3년 합계는 acc, death, inj, serious
acc <- base %>% select(code, sido, sgg) %>% left_join(acc, by = "code") %>%
  mutate(across(where(is.numeric), ~ replace_na(.x, 0)))

# 6) 점검: 전국 합계와 일치하는지, 연도 합 = 3년 합계인지
cat("\n시군구 수:", nrow(acc), "\n")
cat(sprintf("3년 합계 — 사고 %s건, 사망 %s명, 중상자 %s명, 부상 %s명\n",
            format(sum(acc$acc), big.mark = ","), format(sum(acc$death), big.mark = ","),
            format(sum(acc$serious), big.mark = ","), format(sum(acc$inj), big.mark = ",")))
cat("TAAS 전국 합계행:", paste(tot_nat$item, tot_nat$total, collapse = " / "), "\n")
cat("연도 합 ≠ 3년 합계인 칸:", sum(acc$acc != acc$acc_y2022 + acc$acc_y2023 + acc$acc_y2024), "\n")
cat("사고 0건 시군구:", sum(acc$acc == 0), "| 사망 0명 시군구:", sum(acc$death == 0), "\n")
print(acc %>% filter(sgg %in% c("종로구", "부산진구", "군위군", "세종시", "수원시")) %>%
        select(code, sido, sgg, acc, death, serious, inj))

# 7) 저장: CSV(분석용) + 엑셀(한글)
write_excel_csv(acc, file.path(OUT, "03_사고.csv"))
kor <- acc %>% select(code, sido, sgg, acc_y2022, acc_y2023, acc_y2024, acc,
                      death_y2022, death_y2023, death_y2024, death,
                      serious_y2022, serious_y2023, serious_y2024, serious, inj) %>%
  rename("시군구코드" = code, "시도" = sido, "시군구" = sgg,
         "사고_2022" = acc_y2022, "사고_2023" = acc_y2023, "사고_2024" = acc_y2024, "사고(3년 합)" = acc,
         "사망_2022" = death_y2022, "사망_2023" = death_y2023, "사망_2024" = death_y2024, "사망(3년 합)" = death,
         "중상자_2022" = serious_y2022, "중상자_2023" = serious_y2023, "중상자_2024" = serious_y2024,
         "중상자(3년 합)" = serious, "부상자(3년 합)" = inj)
write_xlsx(list("03_사고" = kor), file.path(OUT, "03_사고.xlsx"))
cat("\n저장 완료: out/03_사고.csv, out/03_사고.xlsx\n")
