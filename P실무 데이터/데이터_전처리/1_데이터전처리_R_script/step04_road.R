# =====================================================================
# [전처리 4단계] 국토교통부 지적통계 → 시군구별 도로면적(㎢)
# 입력 : data/국토교통부_지적기본통계집계_면적.csv   (CP949)
#        data/HangJeongDong_ver20241231.geojson     (인천 개편 구 환원용)
#        out/01_시군구_기준목록.csv                   (1단계 결과)
# 출력 : out/04_도로면적.csv (분석용) / out/04_도로면적.xlsx (보기용, 한글 열 이름)
# 핵심 : ① 지목이 '도로'인 땅의 면적만 더한다 (㎡ → ㎢)
#        ② 이 자료는 2025.12.31 기준이라 일부 지역이 2026년 행정구역 이름으로 나온다
#           - 전남광주통합특별시 → 광주 5개 구는 광주광역시, 나머지는 전라남도로 되돌림
#           - 인천 개편 구 → 2024년 구로 되돌림
#               서해구 + 검단구            → 서구
#               영종구                     → 중구
#               제물포구(= 중구 원도심 + 동구) → 두 지역의 면적 비율로 나눠 중구·동구에 배분
#        ③ 일반구(예: 수원시 장안구)는 시로 합침
# 패키지: dplyr, readr, stringr, stringi, sf, writexl
# =====================================================================
library(dplyr)
library(readr)
library(stringr)
library(stringi)
library(sf)
library(writexl)

DATA <- "data"
OUT  <- "out"
METRO <- "(특별시|광역시|특별자치시)$"
base <- read_csv(file.path(OUT, "01_시군구_기준목록.csv"), col_types = cols(code = "c")) %>%
  mutate(sido = stri_trans_nfc(sido), sgg = stri_trans_nfc(sgg))

# 1) 지적통계 읽기 (맥 한글 파일 이름 대비)
fs <- list.files(DATA, full.names = TRUE)
f_jj <- fs[str_detect(stri_trans_nfc(basename(fs)), "지적")][1]
cat("지적통계 파일:", f_jj, "\n")
jj <- read_csv(f_jj, locale = locale(encoding = "CP949"), col_types = cols(.default = "c"))
names(jj) <- stri_trans_nfc(names(jj))
jj <- jj %>% mutate(across(everything(), stri_trans_nfc), 면적 = as.numeric(면적))
cat("통계 기준일자:", unique(jj$`통계 기준일자`), "| 지목 종류:", n_distinct(jj$지목), "개\n")

# 2) 지목 '도로'만 → 행정구역별 합계(㎢)
road <- jj %>% filter(지목 == "도로") %>%
  group_by(행정구역) %>% summarise(road_km2 = sum(면적) / 1e6, .groups = "drop")
cat("도로가 있는 행정구역:", nrow(road), "개\n")

# 3) '시도 시군구' 나누기 + 2026년 이름 되돌리기
GJ_GU <- c("동구", "서구", "남구", "북구", "광산구")
road <- road %>%
  mutate(sido = word(행정구역, 1),
         sgg  = str_replace_all(str_remove(행정구역, "^\\S+\\s*"), " ", ""),
         sgg  = if_else(sgg == "", "세종시", sgg),                                 # '세종특별자치시' 한 단어
         sido = case_when(sido == "전남광주통합특별시" & sgg %in% GJ_GU ~ "광주광역시",
                          sido == "전남광주통합특별시" ~ "전라남도",
                          TRUE ~ sido),
         si   = str_match(sgg, "^(.+?시)(.+구)$")[, 2],                            # 일반구 → 시
         sgg  = if_else(!is.na(si) & !str_detect(sido, METRO), si, sgg))

# 4) 인천 개편 구 처리
inc_new <- c("제물포구", "영종구", "서해구", "검단구")
inc <- road %>% filter(sido == "인천광역시", sgg %in% inc_new) %>% select(sgg, road_km2)
print(inc)
v <- setNames(inc$road_km2, inc$sgg)

#    제물포구 = 중구 원도심 7개 동 + 동구 전체 → 2024년 행정동 경계 면적 비율로 배분
dong <- st_read(file.path(DATA, "HangJeongDong_ver20241231.geojson"), quiet = TRUE) %>%
  mutate(adm_nm = stri_trans_nfc(adm_nm))
yeongjong <- c("영종동", "영종1동", "영종2동", "운서동", "용유동")                 # → 영종구
dong <- dong %>% filter(sgg %in% c("28110", "28140")) %>%
  mutate(dnm = word(adm_nm, -1),
         part = case_when(sgg == "28140" ~ "동구",
                          dnm %in% yeongjong ~ "중구_영종",
                          TRUE ~ "중구_원도심"),
         area = as.numeric(st_area(geometry)))
ar <- dong %>% st_drop_geometry() %>% group_by(part) %>% summarise(area = sum(area))
print(ar)
w_jung <- ar$area[ar$part == "중구_원도심"] / sum(ar$area[ar$part %in% c("중구_원도심", "동구")])
cat(sprintf("제물포구 도로면적 배분 비율: 중구 원도심 %.3f / 동구 %.3f\n", w_jung, 1 - w_jung))

inc_2024 <- tibble(
  sido = "인천광역시",
  sgg  = c("중구", "동구", "서구"),
  road_km2 = c(v["영종구"] + v["제물포구"] * w_jung,
               v["제물포구"] * (1 - w_jung),
               v["서해구"] + v["검단구"]))
road <- road %>% filter(!(sido == "인천광역시" & sgg %in% inc_new)) %>%
  select(sido, sgg, road_km2) %>% bind_rows(inc_2024)

# 5) 시군구별 합계 → 기준목록 229개에 붙이기
road <- road %>% group_by(sido, sgg) %>% summarise(road_km2 = sum(road_km2), .groups = "drop")
out4 <- base %>% select(code, sido, sgg) %>% left_join(road, by = c("sido", "sgg"))
nomatch <- anti_join(road, base, by = c("sido", "sgg"))

# 6) 점검
cat("\n시군구 수:", nrow(out4), "| 도로면적 결측:", sum(is.na(out4$road_km2)),
    "| 기준목록에 안 붙은 이름:", nrow(nomatch), "\n")
print(nomatch)
cat(sprintf("전국 도로면적: %.1f ㎢ (원자료 합계 %.1f ㎢)\n",
            sum(out4$road_km2, na.rm = TRUE), sum(jj$면적[jj$지목 == "도로"]) / 1e6))
print(summary(out4$road_km2))
cat("도로면적 작은 5곳\n");  print(out4 %>% arrange(road_km2) %>% head(5))
cat("도로면적 큰 5곳\n");    print(out4 %>% arrange(desc(road_km2)) %>% head(5))
print(out4 %>% filter(sido == "인천광역시" | sgg %in% c("수원시", "종로구", "세종시")))

# 7) 저장
write_excel_csv(out4, file.path(OUT, "04_도로면적.csv"))
write_xlsx(list("04_도로면적" = out4 %>%
                  mutate(road_km2 = round(road_km2, 3)) %>%
                  rename("시군구코드" = code, "시도" = sido, "시군구" = sgg, "도로면적(㎢)" = road_km2)),
           file.path(OUT, "04_도로면적.xlsx"))
cat("\n저장 완료: out/04_도로면적.csv, out/04_도로면적.xlsx\n")
