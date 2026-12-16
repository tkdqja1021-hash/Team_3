# =====================================================================
# [민감도 분석] TVI 구간 나누기: 5분위 대신 3·4·10분위로 나눠도 치사율 차이가 유지되는가
# 입력 : out/A2_검증_데이터.csv
# 출력 : out/A10_분위민감도.xlsx (한글)
# =====================================================================
library(dplyr); library(readr); library(writexl)
OUT <- "out"
d <- read_csv(file.path(OUT, "A2_검증_데이터.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
long <- bind_rows(lapply(c(3, 4, 5, 10), function(k) d %>% mutate(군 = ntile(TVI, k)) %>% group_by(군) %>%
  summarise(시군구 = n(), 사고 = sum(acc), 사망 = sum(death), .groups = "drop") %>%
  mutate(구분 = paste0(k, "분위"), `치사율(%)` = 100 * 사망 / 사고, .before = 1)))
summ <- long %>% group_by(구분) %>% summarise(`군당 시군구` = paste(range(시군구), collapse = "~"), `최소 사망` = min(사망),
  `치사율(낮음→높음)` = paste(round(`치사율(%)`, 1), collapse = ", "), `최상÷최하` = last(`치사율(%)`) / first(`치사율(%)`), .groups = "drop") %>%
  arrange(as.integer(sub("분위", "", 구분)))
print(summ, width = Inf)
write_xlsx(list("요약" = summ %>% mutate(`최상÷최하` = round(`최상÷최하`, 2)), "분위별" = long %>% mutate(`치사율(%)` = round(`치사율(%)`, 2))),
           file.path(OUT, "A10_분위민감도.xlsx"))
cat("\n저장 완료: out/A10_분위민감도.xlsx\n")
