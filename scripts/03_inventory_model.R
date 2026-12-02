# ============================================================================
# 3-1~3-3. 공통 비용 및 고정형 기준
# ============================================================================

model_items <- model_items %>%
  mutate(
  holding_cost = mean_price * holding_rate,
  daily_holding_cost = holding_cost / operating_days,
  eoq = sqrt(2 * annual_demand * order_cost / holding_cost),
  order_qty = ceiling(eoq),
  ss_baseline = ceiling(z_value * sd_sales * sqrt(protection_period)),
  rop_baseline = ceiling(protection_period * mean_sales + ss_baseline)
  )

# ============================================================================
# 3-4. 효과크기 eta^2 = 그룹 간 제곱합 / 전체 제곱합
# ============================================================================


# 특성별 그룹 수 및 표본 조건 확인
expected_groups <- tibble(feature = feature_columns, expected_n = c(
    7,
    2,
    2,
    2,
    12,
    4
))
feature_candidates <- feature_stats %>%
  left_join(
  select(
    model_items,
    item_id,
    overall_mean = mean_sales,
    overall_sd = sd_sales,
    active_days
  ),
  by = "item_id"
  ) %>%
  group_by(item_id, feature) %>%
  summarise(
  group_count = n(),
  min_days = min(day_count),
  covered_days = sum(day_count),
  mean_gap = (max(mean_sales) - min(mean_sales)) / first(overall_mean),
  eta_squared = if (first(overall_sd) > 0) sum(day_count * (mean_sales - first(overall_mean)) ^ 2) / ((first(active_days) - 1) * first(overall_sd) ^ 2) else 0,
  active_days = first(active_days),
  .groups = "drop"
  ) %>%
  left_join(expected_groups, by = "feature") %>%
  mutate(candidate = group_count == expected_n & covered_days == active_days & min_days >= min_group_days & mean_gap >= min_mean_gap & is.finite(eta_squared))

# 효과크기가 가장 큰 특성 하나 선택
feature_candidates <- feature_candidates %>%
  mutate(allowed_in_model = !feature %in% excluded_features)

selected <- feature_candidates %>%
  filter(candidate, !feature %in% excluded_features) %>%
  arrange(item_id, desc(eta_squared), match(feature, feature_columns)) %>%
  group_by(item_id) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  transmute(item_id, selected_feature = feature)
model_items <- model_items %>%
  left_join(selected, by = "item_id") %>%
  mutate(selected_feature = coalesce(selected_feature, "none"))

# ============================================================================
# 검증 기간 이후 4일 캘린더까지 사용; 미래 판매량 사용 금지
# ============================================================================

policy_calendar <- calendar_df %>%
  filter(date >= test_start, date <= test_end + protection_period) %>%
  arrange(date)
stopifnot(
  nrow(policy_calendar) == operating_days + protection_period,
  all(diff(policy_calendar$date) == 1)
)
feature_lookup <- split(feature_stats, feature_stats$item_id)
make_policy <- function(i) {
  m <- model_items[i, ];
  f <- m$selected_feature[[1]]
  n <- nrow(policy_calendar);
  mu <- rep(m$mean_sales, n);
  sigma <- rep(m$sd_sales, n)
  groups <- rep("none", n);
  fallback <- rep(f == "none", n)
  if (f != "none") {
    groups <- as.character(policy_calendar[[f]])
    tab <- feature_lookup[[m$item_id[[1]]]];
    tab <- tab[tab$feature == f, ]
    j <- match(groups, tab$feature_group)
    ok <- !is.na(j) & !is.na(tab$sd_sales[j]) & tab$day_count[j] >= min_group_days
    ok[is.na(ok)] <- FALSE
    mu[ok] <- tab$mean_sales[j[ok]];
    sigma[ok] <- tab$sd_sales[j[ok]];
    fallback <- !ok
  }
  idx <- seq_len(operating_days)
  demand <- vapply(idx, function(t) sum(mu[t + seq_len(protection_period)]), numeric(1))
  lt_sd <- vapply(idx, function(t) sqrt(sum(sigma[t + seq_len(protection_period)] ^ 2)), numeric(1))
  ss <- ceiling(improved_z * lt_sd)
  if (f == "none") {
    ss[] <- ceiling(improved_z * m$sd_sales * sqrt(protection_period))
    demand[] <- protection_period * m$mean_sales
  }
  # 기본 안전재고를 하한으로 적용 (설정에 따라 활성화)
  if (use_ss_floor) {
    ss <- pmax(ss, m$ss_baseline)
  }
  tibble(
    item_id = m$item_id,
    date = policy_calendar$date[idx],
    selected_feature = f,
    feature_group = groups[idx],
    conditional_mean = mu[idx],
    conditional_sd = sigma[idx],
    order_qty = m$order_qty,
    ss_baseline = m$ss_baseline,
    rop_baseline = m$rop_baseline,
    lt_demand_improved = demand,
    lt_sd_improved = lt_sd,
    ss_improved = ss,
    rop_improved = ceiling(demand + ss),
    fallback_flag = vapply(idx, function(t) any(fallback[t + seq_len(protection_period)]), logical(1))
  )
}

# 상품별 일자별 재고 기준 생성
inventory_policy <- map_dfr(seq_len(nrow(model_items)), make_policy)
