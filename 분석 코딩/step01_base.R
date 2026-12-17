# =====================================================================
# [전처리 1단계] 분석 단위: 2024년 12월 기준 시군구 229개 만들기
# 입력 : data/HangJeongDong_ver20241231.geojson
#        (통계청 SGIS 행정동 경계 기반 가공본, github.com/vuski/admdongkor, WGS84)
# 출력 : out/01_시군구_기준목록.csv   (code, sido, sgg, n_dong)
#        out/01_시군구_경계.gpkg      (5단계 카메라 좌표 배정에 사용)
# 규칙 : 광역시가 아닌 시의 일반구(예: 수원시장안구)는 시로 합친다 → 코드 앞 4자리 + "0"
# 패키지: install.packages(c("sf", "dplyr", "readr", "stringr"))
# =====================================================================
library(sf)
library(dplyr)
library(readr)
library(stringr)

DATA <- "data"
OUT  <- "out"
dir.create(OUT, showWarnings = FALSE)
METRO <- "(특별시|광역시|특별자치시)$"

# 1) 행정동 경계 읽기
dong <- st_read(file.path(DATA, "HangJeongDong_ver20241231.geojson"), quiet = TRUE)
cat("행정동 수:", nrow(dong), "\n")
print(st_drop_geometry(dong)[1, ])

# 2) 행정동 → 시군구 코드 (일반구는 시로 통합)
#    '수원시장안구' → 시 이름 '수원시', 코드 41111 → 41110
dong <- dong %>%
  mutate(
    si_nm   = str_match(sggnm, "^(.+?시)(.+구)$")[, 2],          # 일반구가 아니면 NA
    is_gu   = !is.na(si_nm) & !str_detect(sidonm, METRO),
    code    = if_else(is_gu, paste0(substr(sgg, 1, 4), "0"), sgg),
    sgg_nm  = if_else(is_gu, si_nm, sggnm)
  )

# 3) 시군구 경계 = 소속 행정동 폴리곤 합치기
sf_use_s2(FALSE)                                                 # 경위도 폴리곤을 평면으로 합침(속도·안정성)
dong <- st_make_valid(dong)                                      # 꼬인 폴리곤 정리
sgg <- dong %>%
  group_by(code) %>%
  summarise(sido = first(sidonm), sgg = first(sgg_nm), n_dong = n(), .groups = "drop") %>%
  arrange(code)

# 4) 점검
base <- st_drop_geometry(sgg)
cat("\n시군구 수:", nrow(base), "\n")                            # 229여야 함
print(count(base, sido))
cat("코드 중복:", sum(duplicated(base$code)),
    "| (시도,시군구) 중복:", sum(duplicated(base[, c("sido", "sgg")])), "\n")
print(filter(base, sgg %in% c("수원시", "청주시", "포항시", "창원시")))

# 5) 저장
write_excel_csv(base, file.path(OUT, "01_시군구_기준목록.csv"))   # 엑셀에서 한글 안 깨지게 BOM 포함
st_write(sgg, file.path(OUT, "01_시군구_경계.gpkg"), delete_dsn = TRUE, quiet = TRUE)
cat("\n저장 완료: out/01_시군구_기준목록.csv, out/01_시군구_경계.gpkg\n")
