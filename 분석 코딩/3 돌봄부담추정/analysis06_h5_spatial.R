# =====================================================================
# [확인 가설 H5] 공간 불일치: 치명성 위험이 큰 시군구와 돌봄 부담이 큰 시군구는 겹치지 않는다
# 입력 : out/A5_부담.csv (TVI, 부담 총액 B_tot, 고령 10만명당 B_per10m)
# 출력 : out/A6_H5_공간불일치.xlsx (한글)
#
#  주 검정 : TVI 상위 20%(46곳) ∩ 부담 총액 상위 20%(46곳)
#            무작위로 46곳씩 뽑을 때 기대 겹침 = 46×46/229 ≈ 9.2곳
#            초기하분포 하측 검정 p = P(겹침 ≤ 관측값)  → 우연보다 '덜' 겹치는가
#  보조    : 상위 10%·30%에서도 같은지 / 고령 10만명당 부담 기준 / 순위상관
#  덧붙임  : TVI 상위 20%가 전국 사망·부담에서 차지하는 비중
# 패키지: dplyr, readr, writexl
# =====================================================================
library(dplyr)
library(readr)
library(writexl)
OUT <- "out"
d <- read_csv(file.path(OUT, "A5_부담.csv"), col_types = cols(code = "c"), show_col_types = FALSE)
d <- d %>% mutate(CFR = 100 * death / acc)
n <- nrow(d)

overlap_test <- function(x, y, share) {
  k <- round(n * share)
  top_x <- d$code[rank(-x, ties.method = "first") <= k]
  top_y <- d$code[rank(-y, ties.method = "first") <= k]
  ov <- length(intersect(top_x, top_y))
  tibble(상위비율 = share, 시군구수 = k, 겹침 = ov, 기대겹침 = k * k / n,
         p_적게겹침 = phyper(ov, k, n - k, k),                     # P(겹침 ≤ 관측)
         p_많이겹침 = phyper(ov - 1, k, n - k, k, lower.tail = FALSE))
}

# 1) 주 검정 + 상위 비율 민감도
res <- bind_rows(
  bind_rows(lapply(c(.1, .2, .3), function(s) overlap_test(d$TVI, d$B_tot, s))) %>% mutate(비교 = "TVI vs 부담 총액"),
  bind_rows(lapply(c(.1, .2, .3), function(s) overlap_test(d$TVI, d$B_per10m, s))) %>% mutate(비교 = "TVI vs 고령 10만명당 부담"),
  bind_rows(lapply(c(.1, .2, .3), function(s) overlap_test(d$CFR, d$B_tot, s))) %>% mutate(비교 = "치사율 vs 부담 총액")) %>%
  relocate(비교)
cat("[H5] 상위 집단 겹침 (기대 = 무작위일 때)\n")
print(res %>% mutate(기대겹침 = round(기대겹침, 1), across(starts_with("p_"), ~ signif(.x, 3))), n = 20)

# 2) 순위상관
rc <- function(x, y) { t <- suppressWarnings(cor.test(x, y, method = "spearman")); c(rho = unname(t$estimate), p = t$p.value) }
rr <- rbind("TVI vs 부담 총액" = rc(d$TVI, d$B_tot), "TVI vs 고령 10만명당 부담" = rc(d$TVI, d$B_per10m),
            "치사율 vs 부담 총액" = rc(d$CFR, d$B_tot))
cat("\n순위상관\n"); print(round(rr, 4))

# 3) TVI 상위 20%(46곳)가 전국에서 차지하는 비중
top <- d %>% mutate(grp = if_else(rank(-TVI, ties.method = "first") <= 46, "TVI 상위 20%", "나머지 80%")) %>%
  group_by(grp) %>% summarise(시군구 = n(), 고령인구 = sum(e65_py), 사고 = sum(acc), 사망 = sum(death),
                              중상자 = sum(serious), 부담 = sum(B_tot), .groups = "drop") %>%
  mutate(across(c(고령인구, 사고, 사망, 중상자, 부담), ~ 100 * .x / sum(.x), .names = "{.col}_비중"),
         치사율 = 100 * 사망 / 사고)
cat("\nTVI 상위 20%의 전국 비중(%)\n")
print(top %>% select(grp, 시군구, ends_with("_비중"), 치사율) %>% mutate(across(where(is.double), ~ round(.x, 1))))

# 4) 겹친 시군구 목록
k <- 46
both <- d %>% filter(rank(-TVI, ties.method = "first") <= k, rank(-B_tot, ties.method = "first") <= k) %>%
  transmute(sido, sgg, TVI = round(TVI, 1), 부담_억 = round(B_tot / 1e8, 2))
cat("\n두 상위 20%에 모두 든 시군구\n"); print(both)

# 5) 저장
write_xlsx(list(
  "상위 집단 겹침" = res %>% mutate(상위비율 = paste0(100 * 상위비율, "%"), 기대겹침 = round(기대겹침, 2)) %>%
    rename("상위 비율" = 상위비율, "상위 시군구 수" = 시군구수, "관측 겹침(곳)" = 겹침, "무작위 기대 겹침(곳)" = 기대겹침,
           "p(우연보다 적게 겹침)" = p_적게겹침, "p(우연보다 많이 겹침)" = p_많이겹침),
  "순위상관" = tibble("비교" = rownames(rr), "순위상관 ρ" = round(rr[, "rho"], 4), "유의확률 p" = signif(rr[, "p"], 3)),
  "TVI 상위 20% 비중" = top %>% select(grp, 시군구, ends_with("_비중"), 치사율) %>%
    rename("집단" = grp, "고령인구 비중(%)" = 고령인구_비중, "사고 비중(%)" = 사고_비중, "사망 비중(%)" = 사망_비중,
           "중상자 비중(%)" = 중상자_비중, "부담 비중(%)" = 부담_비중, "치사율(%)" = 치사율),
  "겹친 시군구" = both %>% rename("시도" = sido, "시군구" = sgg, "부담(억원/년)" = 부담_억)),
  file.path(OUT, "A6_H5_공간불일치.xlsx"))
cat("\n저장 완료: out/A6_H5_공간불일치.xlsx\n")
