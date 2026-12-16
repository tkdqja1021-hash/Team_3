# =====================================================================
# [전처리 5단계] 무인교통단속카메라 → 시군구별 단속장비 수(C)
# 입력 : data/전국무인교통단속카메라표준데이터.csv  (CP949)
#        out/01_시군구_경계.gpkg                    (1단계 결과)
# 출력 : out/05_단속카메라.csv (시군구별 대수, 분석용)
#        out/05_단속카메라_장비목록.csv (장비 한 대씩 + 배정된 시군구, 확인·지도용)
#        out/05_단속카메라.xlsx (보기용, 한글 열 이름)
# 순서 : ① 중복 제거  - 같은 장비를 경찰청과 지자체가 둘 다 등록한 경우가 있음
#                       경찰청 제공분을 먼저 남기고 → 관리번호 중복 제거
#                       → 같은 좌표(소수 5자리, 약 1m) + 같은 단속구분 중복 제거
#        ② 설치연도 2024년 이후(2025~) 제외  (설치연도가 비어 있는 장비는 포함)
#        ②-1 단속구분 4(불법주정차 단속) 제외 — 제한속도가 대부분 0이고 모두 지자체 등록. 속도·신호 단속 장비만 사용
#             (주정차 포함 대수는 민감도 분석용으로 05_단속카메라_주정차포함.csv에 따로 저장)
#        ③ 위도·경도로 어느 시군구 경계 안에 있는지 판정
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

# 1) 읽기
fs <- list.files(DATA, full.names = TRUE)
f_cam <- fs[str_detect(stri_trans_nfc(basename(fs)), "단속카메라")][1]
cat("카메라 파일:", f_cam, "\n")
cam <- read_csv(f_cam, locale = locale(encoding = "CP949"), col_types = cols(.default = "c"))
names(cam) <- stri_trans_nfc(names(cam))
cat("원자료:", nrow(cam), "대\n")

cam <- cam %>%
  mutate(id     = 무인교통단속카메라관리번호,
         lat    = round(as.numeric(위도), 5),
         lon    = round(as.numeric(경도), 5),
         kind   = str_remove(단속구분, "^0+"),                         # '02'와 '2'를 같은 값으로
         police = str_starts(stri_trans_nfc(제공기관명), "경찰청"),
         year   = suppressWarnings(as.integer(설치연도)))

# 2) 중복 제거
cam <- cam %>% arrange(desc(police))                                 # 경찰청 제공분을 위로 (순서 유지 정렬)
n0 <- nrow(cam)
cam <- cam %>% filter(!duplicated(id))
n1 <- nrow(cam)
cam <- cam %>% filter(!(duplicated(cbind(lat, lon, kind)) & !is.na(lat)))
n2 <- nrow(cam)
cat(sprintf("중복 제거: %d → 관리번호 기준 %d → 좌표+단속구분 기준 %d\n", n0, n1, n2))

# 3) 설치연도 필터 (2025년 이후 설치 제외, 결측은 포함)
cat("설치연도 분포:\n"); print(table(cut(cam$year, c(-Inf, 2009, 2014, 2019, 2022, 2024, Inf),
                                         labels = c("~2009", "2010~14", "2015~19", "2020~22", "2023~24", "2025~")),
                                     useNA = "ifany"))
cam <- cam %>% filter(is.na(year) | year <= 2024)
cat("2024년까지 설치(결측 포함):", nrow(cam), "대\n")

# 3-1) 단속구분 4(불법주정차) 제외. 주정차 포함 대수는 민감도 분석용으로 따로 센다
cat("단속구분별 대수(2024년까지):\n"); print(table(cam$kind, useNA = "ifany"))
cat(sprintf("단속구분 4 중 제한속도 0: %d / %d대\n", sum(cam$kind == "4" & cam$제한속도 %in% c("0", "00")), sum(cam$kind == "4")))
cam_all <- cam
cam <- cam %>% filter(kind != "4")
cat("주정차(단속구분 4) 제외 후:", nrow(cam), "대\n")

# 4) 좌표 → 시군구 배정
sgg <- st_read(file.path(OUT, "01_시군구_경계.gpkg"), quiet = TRUE)
sf_use_s2(FALSE)                                                      # 1단계와 같은 평면 판정
no_xy <- sum(is.na(cam$lat) | is.na(cam$lon))
pts <- cam %>% filter(!is.na(lat), !is.na(lon)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)
st_crs(sgg) <- st_crs(pts)
pts <- st_join(pts, sgg %>% select(code), join = st_within, left = TRUE)
pts <- pts %>% filter(!duplicated(id))                                # 경계선 위 점이 두 곳에 붙는 경우 대비
cat(sprintf("좌표 없음: %d대 | 경계 밖(바다·좌표오류): %d대 | 시군구 배정: %d대\n",
            no_xy, sum(is.na(pts$code)), sum(!is.na(pts$code))))

# 5) 시군구별 대수
base <- read_csv(file.path(OUT, "01_시군구_기준목록.csv"), col_types = cols(code = "c"))
cnt <- pts %>% st_drop_geometry() %>% filter(!is.na(code)) %>% count(code, name = "cam")
out5 <- base %>% select(code, sido, sgg) %>% left_join(cnt, by = "code") %>%
  mutate(cam = coalesce(cam, 0L))

# 6) 점검
cat("\n시군구 수:", nrow(out5), "| 합계:", sum(out5$cam), "대 | 0대 시군구:",
    paste(out5$sgg[out5$cam == 0], collapse = ", "), "\n")
print(summary(out5$cam))
cat("많은 5곳\n"); print(out5 %>% arrange(desc(cam)) %>% head(5))
cat("적은 5곳\n"); print(out5 %>% arrange(cam) %>% head(5))
#   원자료의 '시군구명'과 좌표로 배정한 시군구가 다른 장비 (좌표 오류 또는 경계 근처)
chk <- pts %>% st_drop_geometry() %>% filter(!is.na(code)) %>%
  left_join(base %>% select(code, sgg_xy = sgg), by = "code") %>%
  mutate(sgg_txt = stri_trans_nfc(시군구명),
         same = str_detect(sgg_txt, fixed(sgg_xy)) | str_detect(sgg_xy, fixed(sgg_txt)))
cat(sprintf("원자료 시군구명과 좌표 배정 결과가 다른 장비: %d대 (%.1f%%)\n",
            sum(!chk$same, na.rm = TRUE), 100 * mean(!chk$same, na.rm = TRUE)))

# 6-1) 민감도 분석용: 주정차 포함 전체 장비의 시군구별 대수
pts_all <- cam_all %>% filter(!is.na(lat), !is.na(lon)) %>% st_as_sf(coords = c("lon", "lat"), crs = 4326, remove = FALSE)
pts_all <- st_join(pts_all, sgg %>% select(code), join = st_within, left = TRUE) %>% filter(!duplicated(id))
cnt_all <- pts_all %>% st_drop_geometry() %>% filter(!is.na(code)) %>% count(code, name = "cam_all")
out5_all <- base %>% select(code, sido, sgg) %>% left_join(cnt_all, by = "code") %>% mutate(cam_all = coalesce(cam_all, 0L))
cat("주정차 포함 전체 배정:", sum(out5_all$cam_all), "대\n")
write_excel_csv(out5_all, file.path(OUT, "05_단속카메라_주정차포함.csv"))

# 7) 저장
write_excel_csv(out5, file.path(OUT, "05_단속카메라.csv"))
write_excel_csv(pts %>% st_drop_geometry() %>%
                  select(id, 시도명, 시군구명, 단속구분, 제한속도, 보호구역구분, year, 제공기관명, lat, lon, code),
                file.path(OUT, "05_단속카메라_장비목록.csv"))
write_xlsx(list("05_시군구별" = out5 %>% rename("시군구코드" = code, "시도" = sido, "시군구" = sgg, "단속장비 수(대)" = cam),
                "05_장비목록" = pts %>% st_drop_geometry() %>%
                  transmute("관리번호" = id, "시도명(원자료)" = 시도명, "시군구명(원자료)" = 시군구명,
                            "단속구분" = 단속구분, "제한속도" = 제한속도, "보호구역구분" = 보호구역구분,
                            "설치연도" = year, "제공기관" = 제공기관명, "위도" = lat, "경도" = lon,
                            "배정 시군구코드" = code)),
           file.path(OUT, "05_단속카메라.xlsx"))
cat("\n저장 완료: out/05_단속카메라.csv, out/05_단속카메라_장비목록.csv, out/05_단속카메라.xlsx\n")
