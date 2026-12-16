# =====================================================================
# [전처리 6단계] 횡단보도 (생활안전지도 도로시설, 팀 좌표 매핑 CSV) → 시군구별 횡단보도 수(X)
# 입력 : data/횡단보도_시군구별_매핑.csv  (UTF-8, 열: sgg5, 시도명, 시군구명, 횡단보도수 / 254행)
#        out/01_시군구_기준목록.csv
# 출력 : out/06_횡단보도.csv (분석용) / out/06_횡단보도.xlsx (보기용, 한글 열 이름)
# 핵심 : 팀원이 좌표로 매핑할 때 쓴 경계가 2026년 행정구역이라 코드가 섞여 있다
#        ① 전남광주통합특별시(12xxx) → 이름으로 광주광역시 5개 구 / 전라남도 22개 시군에 다시 연결
#        ② 일반구(41111 수원시 장안구 등) → 시 코드(41110)로 합침
#        ③ 마지막 줄(sgg5 비어 있음, 61개) = 어느 경계에도 안 들어간 횡단보도 → 제외
#        ④ 부천시: 시 전체(41190) 줄과 일반구(원미·소사·오정) 줄이 함께 있다
#           매핑 경계에서 시 경계와 구 경계가 겹친 것으로 보고, 시 전체 줄만 사용(구 줄은 중복으로 제외)
# 패키지: dplyr, readr, stringr, stringi, writexl
# =====================================================================
library(dplyr)
library(readr)
library(stringr)
library(stringi)
library(writexl)

DATA <- "data"
OUT  <- "out"
base <- read_csv(file.path(OUT, "01_시군구_기준목록.csv"), col_types = cols(code = "c")) %>%
  mutate(sido = stri_trans_nfc(sido), sgg = stri_trans_nfc(sgg))
codeset <- base$code

# 1) 읽기
fs <- list.files(DATA, full.names = TRUE)
f_cw <- fs[str_detect(stri_trans_nfc(basename(fs)), "횡단보도")][1]
cat("횡단보도 파일:", f_cw, "\n")
cw <- read_csv(f_cw, col_types = cols(sgg5 = "c", 횡단보도수 = "d", .default = "c"))
names(cw) <- stri_trans_nfc(names(cw))
cw <- cw %>% mutate(시도명 = stri_trans_nfc(시도명), 시군구명 = stri_trans_nfc(시군구명))
cat("행 수:", nrow(cw), "| 횡단보도 합계:", format(sum(cw$횡단보도수), big.mark = ","), "\n")

# 2) 시군구 배정 안 된 줄(sgg5 비어 있음) 따로 보관 후 제외
unassigned <- sum(cw$횡단보도수[is.na(cw$sgg5)])
cw <- cw %>% filter(!is.na(sgg5))
cat("경계 밖(시군구 미배정):", unassigned, "개 → 제외\n")

# 3) 코드 맞추기
GJ_GU <- c("동구", "서구", "남구", "북구", "광산구")
key <- base %>% select(code, sido, sgg)
cw <- cw %>%
  mutate(sgg_nm = str_remove(시군구명, "\\(개편 전\\)"),                        # '중구(개편 전)' → '중구'
         sido_fix = case_when(시도명 == "전남광주통합특별시" & sgg_nm %in% GJ_GU ~ "광주광역시",
                              시도명 == "전남광주통합특별시" ~ "전라남도",
                              TRUE ~ 시도명)) %>%
  left_join(key %>% rename(code_nm = code), by = c("sido_fix" = "sido", "sgg_nm" = "sgg")) %>%
  mutate(code = case_when(sgg5 %in% codeset ~ sgg5,                                   # ① 코드 그대로 맞음
                          paste0(substr(sgg5, 1, 4), "0") %in% codeset &
                            substr(sgg5, 1, 2) != "12" ~ paste0(substr(sgg5, 1, 4), "0"),   # ② 일반구 → 시
                          TRUE ~ code_nm))                                             # ③ 전남광주 → 이름으로

how <- cw %>% mutate(how = case_when(sgg5 == code ~ "코드 그대로",
                                     substr(sgg5, 1, 2) == "12" ~ "전남광주 → 이름으로 연결",
                                     !is.na(code) ~ "일반구 → 시",
                                     TRUE ~ "연결 실패"))
print(count(how, how))
print(how %>% filter(how == "일반구 → 시") %>% select(sgg5, 시군구명, code, 횡단보도수) %>% head(8))

# 4) 시 전체 줄이 따로 있는 시의 일반구 줄은 중복으로 제외 (부천시)
city_rows <- cw$sgg5[cw$sgg5 %in% codeset]
dup_gu <- cw %>% filter(!(sgg5 %in% codeset), substr(sgg5, 1, 2) != "12",
                        paste0(substr(sgg5, 1, 4), "0") %in% city_rows)
cat("\n시 전체 줄과 겹쳐 제외한 일반구 줄:\n"); print(dup_gu %>% select(sgg5, 시군구명, 횡단보도수))
cw <- cw %>% filter(!(sgg5 %in% dup_gu$sgg5))
dup_n <- sum(dup_gu$횡단보도수)

# 5) 시군구별 합계
cnt <- cw %>% filter(!is.na(code)) %>% group_by(code) %>%
  summarise(xwalk = sum(횡단보도수), n_rows = n(), .groups = "drop")
out6 <- base %>% select(code, sido, sgg) %>% left_join(cnt, by = "code")

# 6) 점검
cat("\n시군구 수:", nrow(out6), "| 결측:", sum(is.na(out6$xwalk)), "| 0개:", sum(out6$xwalk == 0, na.rm = TRUE), "\n")
cat("사용한 횡단보도:", format(sum(out6$xwalk, na.rm = TRUE), big.mark = ","),
    "개 (원자료", format(sum(cw$횡단보도수) + unassigned + dup_n, big.mark = ","), "개 중 미배정", unassigned,
    "개, 부천 중복", dup_n, "개 제외)\n")
print(summary(out6$xwalk))
cat("적은 5곳\n"); print(out6 %>% arrange(xwalk) %>% head(5))
cat("많은 5곳\n"); print(out6 %>% arrange(desc(xwalk)) %>% head(5))
cat("여러 줄이 합쳐진 시군구(일반구 통합 등)\n")
print(out6 %>% filter(n_rows > 1))

# 7) 저장
write_excel_csv(out6 %>% select(-n_rows), file.path(OUT, "06_횡단보도.csv"))
write_xlsx(list("06_횡단보도" = out6 %>% select(-n_rows) %>%
                  rename("시군구코드" = code, "시도" = sido, "시군구" = sgg, "횡단보도 수(개)" = xwalk)),
           file.path(OUT, "06_횡단보도.xlsx"))
cat("\n저장 완료: out/06_횡단보도.csv, out/06_횡단보도.xlsx\n")
