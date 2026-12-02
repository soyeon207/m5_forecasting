# ============================================================================
# 1-1. 기존 전처리 보완: 로컬 data/ 또는 기존 루트 우선
# ============================================================================

read_input <- function(name) {
  paths <- c(file.path("data", name), name)
  local <- paths[file.exists(paths)]
  read_csv(if (length(local)) local[1] else paste0(base_url, "/", name), show_col_types = FALSE)
}
sales_raw <- read_input("sales_train_evaluation_CA_1.csv")
prices_raw <- read_input("sell_prices_CA_1.csv")
calendar_raw <- read_input("calendar.csv")

# 달력 변수와 판매 특성 추가
calendar_df <- calendar_raw %>%
  select(
  d,
  date,
  wm_yr_wk,
  weekday,
  wday,
  month,
  year,
  event_name_1,
  event_type_1,
  event_name_2,
  event_type_2,
  snap_CA
  ) %>%
  mutate(
  date = as.Date(date),
  is_weekend = weekday %in% c("Saturday", "Sunday"),
  is_event = !is.na(event_name_1) | !is.na(event_name_2),
  season = case_when(
    month %in% 3:5 ~ "Spring",
    month %in% 6:8 ~ "Summer",
    month %in% 9:11 ~ "Autumn",
    TRUE ~ "Winter"
  )
  )

# 매장별 주간 판매가격 정리
prices_df <- prices_raw %>%
  filter(store_id == target_store) %>%
  select(item_id, wm_yr_wk, sell_price)
stopifnot(
  !anyDuplicated(calendar_df$d),
  !anyDuplicated(calendar_df$date),
  !anyDuplicated(prices_df[c("item_id", "wm_yr_wk")])
)

# 일별 판매량을 Long 형식으로 변환
sales_long <- sales_raw %>%
  filter(store_id == target_store) %>%
  select(
  item_id,
  dept_id,
  cat_id,
  starts_with("d_")
  ) %>%
  pivot_longer(starts_with("d_"), names_to = "d", values_to = "sales") %>%
  mutate(sales = as.numeric(sales))

# 판매량·달력·가격 결합
df_clean <- sales_long %>%
  left_join(calendar_df, by = "d") %>%
  left_join(prices_df, by = c("item_id", "wm_yr_wk")) %>%
  mutate(has_price = !is.na(sell_price), revenue = sales * coalesce(sell_price, 0)) %>%
  arrange(item_id, date)
stopifnot(
  nrow(df_clean) == nrow(sales_long),
  !anyNA(df_clean$date),
  !anyNA(df_clean$sales),
  all(is.finite(df_clean$sales)),
  all(df_clean$sales >= 0),
  all(df_clean$sales == floor(df_clean$sales)),
  !anyDuplicated(df_clean[c("item_id", "date")]),
  all(is.finite(df_clean$sell_price[df_clean$has_price])),
  all(df_clean$sell_price[df_clean$has_price] > 0)
)
rm(sales_long, sales_raw, prices_raw)

# ============================================================================
# 1-2. 기간 분리
# ============================================================================

test_end <- max(df_clean$date);
test_start <- test_end - 364
train_end <- test_start - 1;
train_start <- train_end - 364
train_data <- filter(df_clean, date >= train_start, date <= train_end)
test_data <- filter(df_clean, date >= test_start, date <= test_end)
stopifnot(
  train_start == as.Date("2014-05-24"),
  test_end == as.Date("2016-05-22"),
  all(count(train_data, item_id)$n == 365),
  all(count(test_data, item_id)$n == 365),
  setequal(train_data$item_id, test_data$item_id)
)

# 분석 기간별 가격 결측 확인
quality_summary <- bind_rows(
  train_data %>%
    summarise(
    period = "train",
    rows = n(),
    missing_price_days = sum(!has_price),
    positive_sales_without_price = sum(!has_price & sales > 0)
    ),
  test_data %>%
    summarise(
    period = "test",
    rows = n(),
    missing_price_days = sum(!has_price),
    positive_sales_without_price = sum(!has_price & sales > 0)
    )
)
if (any(quality_summary$positive_sales_without_price > 0)) warning("가격 결측 및 양수 판매량 확인: data_quality.csv")

# ============================================================================
# 1-3. 기존 전체 기간 통계는 참고용으로 유지
# ============================================================================

basic_stats <- df_clean %>%
  group_by(item_id, dept_id, cat_id) %>%
  summarise(
  total_sales = sum(sales),
  mean_sales = mean(sales),
  sd_sales = sd(sales),
  cv_sales = if_else(mean_sales > 0, sd_sales / mean_sales, NA_real_),
  .groups = "drop"
  )
cat_summary <- basic_stats %>%
  group_by(cat_id) %>%
  summarise(
  item_count = n(),
  mean_of_mean = mean(mean_sales),
  median_of_mean = median(mean_sales),
  max_of_mean = max(mean_sales),
  mean_cv = mean(cv_sales, na.rm = TRUE),
  median_cv = median(cv_sales, na.rm = TRUE),
  .groups = "drop"
  )

# 유효일 기준 상품별 통계 및 연간 수요량 환산
train_basic_stats <- train_data %>%
  group_by(item_id, dept_id, cat_id) %>%
  summarise(
  active_days = sum(has_price),
  active_ratio = active_days / operating_days,
  total_sales = sum(sales[has_price]),
  mean_sales = if (active_days > 0) mean(sales[has_price]) else NA_real_,
  sd_sales = sd(sales[has_price]),
  cv_sales = if_else(mean_sales > 0, sd_sales / mean_sales, NA_real_),
  mean_price = if (active_days > 0) mean(sell_price[has_price]) else NA_real_,
  zero_sales_ratio = if (active_days > 0) mean(sales[has_price] == 0) else NA_real_,
  annual_demand = mean_sales * operating_days,
  .groups = "drop"
  )

# ============================================================================
# 1-4. 분석 기간 ABC (기존 누적비중 기준 유지)
# ============================================================================

abc_table <- train_data %>%
  group_by(item_id, dept_id, cat_id) %>%
  summarise(sales_1y = sum(sales), revenue_1y = sum(revenue), .groups = "drop") %>%
  arrange(desc(revenue_1y), item_id)
stopifnot(sum(abc_table$revenue_1y) > 0)
abc_table <- abc_table %>%
  mutate(
  total_revenue = sum(revenue_1y),
  rev_share = revenue_1y / total_revenue,
  cum_share = cumsum(rev_share),
  abc_grade = case_when(cum_share <= .80 ~ "A", cum_share <= .95 ~ "B", TRUE ~ "C")
  )
abc_summary <- abc_table %>%
  group_by(abc_grade) %>%
  summarise(
  item_count = n(),
  item_pct = 100 * n() / nrow(abc_table),
  revenue_sum = sum(revenue_1y),
  revenue_pct = 100 * sum(rev_share),
  .groups = "drop"
  )
item_stats <- left_join(train_basic_stats, abc_table, by = c("item_id", "dept_id", "cat_id")) %>%
  mutate(
  exclusion_reason = case_when(
    abc_grade != "A" ~ "not_A",
    active_ratio < min_active_ratio ~ "insufficient_price_days",
    !is.finite(annual_demand) | annual_demand <= 0 ~ "invalid_demand",
    !is.finite(mean_price) | mean_price <= 0 ~ "invalid_price",
    !is.finite(sd_sales) ~ "invalid_sd",
    TRUE ~ NA_character_
  ),
  eligible = is.na(exclusion_reason)
  )

# 재고관리 모형 적용 대상 선정
model_items <- filter(item_stats, eligible)
stopifnot(nrow(model_items) > 0)
train_a <- semi_join(train_data, model_items, by = "item_id")
test_a <- semi_join(test_data, model_items, by = "item_id")
rm(df_clean, train_data, test_data)
