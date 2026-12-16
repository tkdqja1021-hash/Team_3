# =====================================================================
# [전처리 7단계] 1~6단계 결과 합치기 → 시군구 통합 데이터셋 + 점검 + 엑셀 모음
# 입력 : out/01_시군구_기준목록.csv, 02_인구.csv, 03_사고.csv, 04_도로면적.csv,
#        05_단속카메라.csv, 06_횡단보도.csv
# 출력 : out/07_시군구_통합.csv          (본 분석에 쓰는 데이터셋, 영어 열 이름)
#        out/전처리_결과_모음.xlsx         (단계별 시트 + 통합 시트, 한글 열 이름)
# 점검 : ① 229개 모두 붙었는지, 결측 없는지
#        ② 논리 점검 (중상자 ≤ 부상자, 80세 이상 ≤ 65세 이상 ≤ 총인구 등)
#        ③ 이상치: 인구 대비·도로면적 대비 값이 다른 시군구와 크게 다른 곳
# 패키지: dplyr, readr, tidyr, writexl
# =====================================================================
library(dplyr)
library(readr)
library(tidyr)
library(writexl)

OUT <- "out"
rd <- function(f) read_csv(file.path(OUT, f), col_types = cols(code = "c"), show_col_types = FALSE)
base <- rd("01_시군구_기준목록.csv")
pop  <- rd("02_인구.csv")
acc  <- rd("03_사고.csv")
road <- rd("04_도로면적.csv")
cam  <- rd("05_단속카메라.csv")
xw   <- rd("06_횡단보도.csv")

# 1) 합치기 (code 기준, 시도·시군구 이름은 1단계 것만 사용)
d <- base %>%
  left_join(pop  %>% select(code, tot_2022:tot_2024, e65_2022:e65_2024, e80_2022:e80_2024,
                            tot_py, e65_py, e80_py), by = "code") %>%
  left_join(acc  %>% select(-sido, -sgg), by = "code") %>%
  left_join(road %>% select(code, road_km2), by = "code") %>%
  left_join(cam  %>% select(code, cam), by = "code") %>%
  left_join(xw   %>% select(code, xwalk), by = "code")

# 2) 점검 ① 개수·결측
key_vars <- c("tot_py", "e65_py", "e80_py", "acc", "death", "serious", "inj", "road_km2", "cam", "xwalk")
cat("시군구 수:", nrow(d), "| 코드 중복:", sum(duplicated(d$code)), "\n")
cat("변수별 결측:\n"); print(colSums(is.na(d[key_vars])))

# 3) 점검 ② 논리 (위반 0이어야 함)
logic <- c("80세이상 > 65세이상"     = sum(d$e80_py > d$e65_py),
           "65세이상 > 총인구"        = sum(d$e65_py > d$tot_py),
           "중상자 > 부상자"           = sum(d$serious > d$inj),
           "사망 > 사고"               = sum(d$death > d$acc),
           "도로면적 0 이하"           = sum(d$road_km2 <= 0))
cat("\n논리 점검(위반 건수):\n"); print(logic)

# 4) 점검 ③ 이상치: 비율로 바꿔서 사분위범위(IQR) 3배 밖에 있는 시군구
d <- d %>% mutate(
  sh65      = 100 * e65_py / tot_py,                 # 65세 이상 비율(%)
  acc_rate  = 1e5 * acc / e65_py,                    # 사고율(고령 10만 명당)
  cfr       = 100 * death / acc,                     # 치사율(%)
  cam_dens  = cam / road_km2,                        # 도로 1㎢당 단속장비
  xw_dens   = xwalk / road_km2)                      # 도로 1㎢당 횡단보도
flag <- function(x) { q <- quantile(x, c(.25, .75), na.rm = TRUE); i <- q[2] - q[1]; x < q[1] - 3 * i | x > q[2] + 3 * i }
out_tab <- d %>%
  select(code, sido, sgg, sh65, acc_rate, cfr, cam_dens, xw_dens) %>%
  pivot_longer(sh65:xw_dens, names_to = "var", values_to = "value") %>%
  group_by(var) %>% filter(flag(value)) %>% ungroup() %>% arrange(var, desc(value))
cat("\n극단값(IQR 3배 밖) 시군구:\n"); print(out_tab, n = 50)
cat("\n변수 요약:\n"); print(summary(d %>% select(sh65, acc_rate, cfr, cam_dens, xw_dens)))

# 5) 저장: 분석용 CSV
write_excel_csv(d, file.path(OUT, "07_시군구_통합.csv"))

# 6) 저장: 엑셀 모음 (시트별 한글 열 이름)
k_base <- base %>% rename("시군구코드" = code, "시도" = sido, "시군구" = sgg, "행정동 수" = n_dong)
k_pop <- pop %>% select(code, sido, sgg, tot_2022:tot_2024, e65_2022:e65_2024, e80_2022:e80_2024, tot_py, e65_py, e80_py) %>%
  rename("시군구코드" = code, "시도" = sido, "시군구" = sgg,
         "총인구_2022" = tot_2022, "총인구_2023" = tot_2023, "총인구_2024" = tot_2024,
         "65세이상_2022" = e65_2022, "65세이상_2023" = e65_2023, "65세이상_2024" = e65_2024,
         "80세이상_2022" = e80_2022, "80세이상_2023" = e80_2023, "80세이상_2024" = e80_2024,
         "총인구 인년(3년 합)" = tot_py, "65세이상 인년(3년 합)" = e65_py, "80세이상 인년(3년 합)" = e80_py)
k_acc <- acc %>% select(code, sido, sgg, acc_y2022, acc_y2023, acc_y2024, acc, death_y2022, death_y2023, death_y2024, death,
                        serious_y2022, serious_y2023, serious_y2024, serious, inj) %>%
  rename("시군구코드" = code, "시도" = sido, "시군구" = sgg,
         "사고_2022" = acc_y2022, "사고_2023" = acc_y2023, "사고_2024" = acc_y2024, "사고(3년 합)" = acc,
         "사망_2022" = death_y2022, "사망_2023" = death_y2023, "사망_2024" = death_y2024, "사망(3년 합)" = death,
         "중상자_2022" = serious_y2022, "중상자_2023" = serious_y2023, "중상자_2024" = serious_y2024,
         "중상자(3년 합)" = serious, "부상자(3년 합)" = inj)
k_road <- road %>% mutate(road_km2 = round(road_km2, 3)) %>%
  rename("시군구코드" = code, "시도" = sido, "시군구" = sgg, "도로면적(㎢)" = road_km2)
k_cam <- cam %>% rename("시군구코드" = code, "시도" = sido, "시군구" = sgg, "단속장비 수(대)" = cam)
k_xw  <- xw  %>% rename("시군구코드" = code, "시도" = sido, "시군구" = sgg, "횡단보도 수(개)" = xwalk)
k_all <- d %>% transmute(
  "시군구코드" = code, "시도" = sido, "시군구" = sgg,
  "총인구 인년" = tot_py, "65세이상 인년" = e65_py, "80세이상 인년" = e80_py,
  "65세이상 비율(%)" = round(sh65, 2),
  "사고(건)" = acc, "사망(명)" = death, "중상자(명)" = serious, "부상자(명)" = inj,
  "사고율(고령 10만 명당)" = round(acc_rate, 1), "치사율(%)" = round(cfr, 2),
  "도로면적(㎢)" = round(road_km2, 3), "단속장비(대)" = cam, "횡단보도(개)" = xwalk,
  "도로 1㎢당 단속장비" = round(cam_dens, 2), "도로 1㎢당 횡단보도" = round(xw_dens, 1))
k_out <- out_tab %>% mutate(var = recode(var, sh65 = "65세이상 비율(%)", acc_rate = "사고율(고령 10만 명당)",
                                         cfr = "치사율(%)", cam_dens = "도로 1㎢당 단속장비", xw_dens = "도로 1㎢당 횡단보도"),
                            value = round(value, 2)) %>%
  rename("시군구코드" = code, "시도" = sido, "시군구" = sgg, "변수" = var, "값" = value)
write_xlsx(list("07_통합" = k_all, "01_시군구" = k_base, "02_인구" = k_pop, "03_사고" = k_acc,
                "04_도로면적" = k_road, "05_단속장비" = k_cam, "06_횡단보도" = k_xw, "점검_극단값" = k_out),
           file.path(OUT, "전처리_결과_모음.xlsx"))
cat("\n저장 완료: out/07_시군구_통합.csv, out/전처리_결과_모음.xlsx\n")
