# ==============================================================================
# 0. 패키지 로드 및 기본 설정
# ==============================================================================
# install.packages(c("tidyverse", "lubridate", "scales"))
library(tidyverse)
library(lubridate)
library(scales)

target_store <- "CA_1"

# ==============================================================================
# 1. 데이터 전처리
# ==============================================================================
# 파일 경로 (현재 작업 디렉터리 기준)
base_url <- "https://raw.githubusercontent.com/soyeon207/m5_forecasting/main"

sales_raw  <- read_csv(file.path(base_url, "sales_train_evaluation_CA_1.csv"), show_col_types = FALSE)
prices_raw <- read_csv(file.path(base_url, "sell_prices_CA_1.csv"), show_col_types = FALSE)
calendar_raw    <- read_csv(file.path(base_url, "calendar.csv"), show_col_types = FALSE) %>%
  mutate(date = as.Date(date))

# (1) 일별 판매량(d_*) Long 변환
sales_long <- sales_raw %>%
  filter(store_id == target_store) %>%
  pivot_longer(
    cols = starts_with("d_"),
    names_to = "d",
    values_to = "sales"
  ) %>%
  mutate(sales = as.numeric(sales))

# (2) calendar.csv 날짜 및 주차 정보 결합
calendar_df <- calendar_raw %>%
  select(d, date, wm_yr_wk, weekday, wday, month, year, event_name_1) %>%
  mutate(date = as.Date(date))

# (3) sell_prices_CA_1.csv 주간 가격 결합 및 일별 판매액 계산
prices_df <- prices_raw %>%
  filter(store_id == target_store) %>%
  select(item_id, wm_yr_wk, sell_price)

df_clean <- sales_long %>%
  left_join(calendar_df, by = "d") %>%
  left_join(prices_df, by = c("item_id", "wm_yr_wk")) %>%
  mutate(
    sell_price = replace_na(sell_price, 0),
    revenue    = sales * sell_price
  ) %>%
  arrange(item_id, date)


# ==============================================================================
# 2. 기초 통계 (상품별 일평균 판매량, 표준편차, 변동계수 및 시각화)
# ==============================================================================
basic_stats <- df_clean %>%
  group_by(item_id, dept_id, cat_id) %>%
  summarise(
    total_sales = sum(sales, na.rm = TRUE),
    mean_sales  = mean(sales, na.rm = TRUE),
    sd_sales    = sd(sales, na.rm = TRUE),
    cv_sales    = if_else(mean_sales > 0, sd_sales / mean_sales, NA_real_),
    .groups = "drop"
  ) %>%
  arrange(desc(mean_sales))

print(head(basic_stats, 10))

# 카테고리별 기초 통계 요약표
cat_summary <- basic_stats %>%
  group_by(cat_id) %>%
  summarise(
    item_count     = n(),
    mean_of_mean   = mean(mean_sales, na.rm = TRUE),
    median_of_mean = median(mean_sales, na.rm = TRUE),
    max_of_mean    = max(mean_sales, na.rm = TRUE),
    mean_cv        = mean(cv_sales, na.rm = TRUE),
    median_cv      = median(cv_sales, na.rm = TRUE),
    .groups = "drop"
  )

print(cat_summary)

# 히스토그램: 상품별 일평균 판매량 분포
ggplot(basic_stats, aes(x = mean_sales)) +
  geom_histogram(bins = 35, fill = "#2B6CB0", color = "white") +
  labs(
    title = paste0(target_store, " 상품별 일평균 판매량 히스토그램"),
    x = "일평균 판매량 (개/일)",
    y = "상품 수"
  ) +
  theme_minimal(base_family = "AppleGothic")

# 박스플롯: 카테고리별 일평균 판매량 분포
ggplot(basic_stats, aes(x = cat_id, y = mean_sales, fill = cat_id)) +
  geom_boxplot(outlier.alpha = 0.3) +
  coord_cartesian(ylim = c(0, quantile(basic_stats$mean_sales, 0.95, na.rm = TRUE))) +
  labs(
    title = paste0(target_store, " 카테고리별 일평균 판매량 박스플롯 (상위 95% 구간)"),
    x = "카테고리",
    y = "일평균 판매량 (개/일)"
  ) +
  theme_minimal(base_family = "AppleGothic") +
  theme(legend.position = "none")


# ==============================================================================
# 3. ABC 분류 (최근 1년 판매액 기준 · 파레토 차트 · 등급표)
# ==============================================================================
max_date <- max(df_clean$date, na.rm = TRUE)
start_1y <- max_date - days(364)  # 2015-05-24 ~ 2016-05-22 (365일)

abc_table <- df_clean %>%
  filter(date >= start_1y & date <= max_date) %>%
  group_by(item_id, dept_id, cat_id) %>%
  summarise(
    sales_1y   = sum(sales, na.rm = TRUE),
    revenue_1y = sum(revenue, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(revenue_1y)) %>%
  mutate(
    total_revenue = sum(revenue_1y, na.rm = TRUE),
    rev_share     = if_else(total_revenue > 0, revenue_1y / total_revenue, 0),
    cum_share     = cumsum(rev_share),
    abc_grade     = case_when(
      cum_share <= 0.80 ~ "A",
      cum_share <= 0.95 ~ "B",
      TRUE              ~ "C"
    ),
    abc_grade = factor(abc_grade, levels = c("A", "B", "C"))
  )

# ABC 등급 요약표
abc_summary <- abc_table %>%
  group_by(abc_grade) %>%
  summarise(
    item_count  = n(),
    item_pct    = round(item_count / nrow(abc_table) * 100, 1),
    revenue_sum = sum(revenue_1y, na.rm = TRUE),
    revenue_pct = round(revenue_sum / first(total_revenue) * 100, 1),
    .groups = "drop"
  )

print(abc_summary)

# 파레토 차트 (1년 판매액 막대 + 누적기여도 곡선)
max_rev <- max(abc_table$revenue_1y, na.rm = TRUE)

ggplot(abc_table, aes(x = reorder(item_id, -revenue_1y))) +
  geom_col(aes(y = revenue_1y, fill = abc_grade), width = 0.8) +
  geom_line(
    aes(y = cum_share * max_rev, group = 1),
    color = "#111827",
    linewidth = 0.8
  ) +
  geom_hline(yintercept = 0.80 * max_rev, linetype = "dashed", color = "#DC2626") +
  geom_hline(yintercept = 0.95 * max_rev, linetype = "dotted", color = "#2563EB") +
  scale_y_continuous(
    name = "1년 판매액 ($)",
    labels = comma,
    sec.axis = sec_axis(
      ~ . / max_rev,
      name = "누적 매출 기여도",
      labels = percent_format(accuracy = 1)
    )
  ) +
  labs(
    title = paste0(target_store, " 최근 1년 판매액 기준 ABC 파레토 차트"),
    x = "상품 (매출액 내림차순)",
    fill = "등급"
  ) +
  theme_minimal(base_family = "AppleGothic") +
  theme(
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank(),
    panel.grid.major.x = element_blank()
  )