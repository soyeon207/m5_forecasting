# ============================================================================
# 2-1~2-4. 조건별 판매 특성 (유효일만)
# ============================================================================

feature_columns <- c(
  "weekday",
  "is_weekend",
  "is_event",
  "snap_CA",
  "month",
  "season"
)
feature_stats <- map_dfr(feature_columns, function(f) {
    train_a %>%
      filter(has_price) %>%
      mutate(feature_group = as.character(.data[[f]])) %>%
      filter(!is.na(feature_group)) %>%
      group_by(item_id, feature_group) %>%
      summarise(
      day_count = n(),
      mean_sales = mean(sales),
      sd_sales = sd(sales),
      .groups = "drop"
      ) %>%
      mutate(feature = f)
}) %>%
  select(
  item_id,
  feature,
  feature_group,
  everything()
  )

# ============================================================================
# 2-5. 연속 4일 비중첩 구간; 결측일을 먼저 삭제하지 않음
# ============================================================================

normality_p <- function(x) {
  if (length(x) < 3 || length(x) > 5000 || length(unique(x)) < 2) return(NA_real_)
  shapiro.test(x)$p.value
}
normality_label <- function(p) case_when(is.na(p) ~ "untestable", p < .05 ~ "rejected", TRUE ~ "not_rejected")
daily_normality <- train_a %>%
  filter(has_price) %>%
  group_by(item_id) %>%
  summarise(shapiro_p_value = normality_p(sales), .groups = "drop")
lt_normality <- train_a %>%
  mutate(block = as.integer(date - train_start) %/% protection_period) %>%
  group_by(item_id, block) %>%
  summarise(valid = n() == protection_period && all(has_price), block_sales = sum(sales), .groups = "drop") %>%
  filter(valid) %>%
  group_by(item_id) %>%
  summarise(lt_sample_count = n(), lt_shapiro_p_value = normality_p(block_sales), .groups = "drop")

# ============================================================================
# 2-6. ABC-XYZ
# ============================================================================

item_stats <- item_stats %>%
  left_join(daily_normality, by = "item_id") %>%
  left_join(lt_normality, by = "item_id") %>%
  mutate(
  normality_result = if_else(eligible, normality_label(shapiro_p_value), NA_character_),
  lt_normality_result = if_else(eligible, normality_label(lt_shapiro_p_value), NA_character_),
  xyz_grade = case_when(
    !eligible ~ NA_character_,
    cv_sales <= .5 ~ "X",
    cv_sales <= 1 ~ "Y",
    TRUE ~ "Z"
  ),
  abc_xyz_grade = if_else(eligible, paste0(abc_grade, xyz_grade), NA_character_)
  )

# 재고관리 모형 적용 대상 선정
model_items <- filter(item_stats, eligible)
