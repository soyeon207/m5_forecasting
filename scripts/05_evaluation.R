# ============================================================================
# 4-3. 완료 보충주기: 첫 입고 이전 및 마지막 입고 이후 제외
# ============================================================================

cycle_counts <- function(received, lost) {
  starts <- which(received > 0)
  if (length(starts) < 2) return(c(completed = 0, successful = 0))
  success <- vapply(
    seq_len(length(starts) - 1),
    function(i) !any(lost[starts[i]:(starts[i + 1] - 1)] > 0),
    logical(1)
  )
  c(completed = length(success), successful = sum(success))
}
ratio_pct <- function(a, b) ifelse(b > 0, 100 * a / b, NA_real_)

# 상품별 서비스 수준 및 비용 집계
simulation_summary <- simulation_daily %>%
  arrange(item_id, model_type, date) %>%
  group_by(item_id, model_type) %>%
  summarise(
  simulation_days = n(),
  initial_inventory = first(initial_inventory),
  final_inventory = last(ending_inventory),
  final_on_order = last(on_order_after),
  avg_inventory = mean(ending_inventory),
  total_demand = sum(actual_demand),
  total_fulfilled_demand = sum(fulfilled_demand),
  total_lost_sales = sum(lost_sales),
  stockout_days = sum(stockout_flag),
  stockout_rate = ratio_pct(stockout_days, simulation_days),
  fill_rate = ratio_pct(total_fulfilled_demand, total_demand),
  completed_cycles = unname(cycle_counts(received_qty, lost_sales)[1]),
  successful_cycles = unname(cycle_counts(received_qty, lost_sales)[2]),
  cycle_service_level = ratio_pct(successful_cycles, completed_cycles),
  order_count = sum(reorder_flag),
  total_ordered_qty = sum(ordered_qty),
  total_received_qty = sum(received_qty),
  missing_price_days = sum(!has_price),
  positive_sales_without_price = sum(!has_price & actual_demand > 0),
  total_ordering_cost = sum(daily_ordering_cost),
  total_holding_cost = sum(daily_holding_cost),
  total_inventory_cost = total_ordering_cost + total_holding_cost,
  .groups = "drop"
  ) %>%
  left_join(
  select(
    model_items,
    item_id,
    dept_id,
    cat_id,
    abc_grade,
    xyz_grade,
    abc_xyz_grade,
    selected_feature
  ),
  by = "item_id"
  )

# ============================================================================
# 4-4~4-5. 비용 및 권장 모형 (CSL NA는 달성으로 간주하지 않음)
# ============================================================================


# 두 모형의 성능 및 목표 달성 여부 비교
model_comparison <- simulation_summary %>%
  select(
  item_id,
  model_type,
  avg_inventory,
  order_count,
  stockout_rate,
  fill_rate,
  cycle_service_level,
  total_lost_sales,
  total_inventory_cost
  ) %>%
  pivot_wider(
  names_from = model_type,
  values_from = c(
    avg_inventory,
    order_count,
    stockout_rate,
    fill_rate,
    cycle_service_level,
    total_lost_sales,
    total_inventory_cost
  ),
  names_glue = "{.value}_{model_type}"
  ) %>%
  mutate(
  stockout_reduction_pp = stockout_rate_baseline - stockout_rate_improved,
  csl_increase_pp = cycle_service_level_improved - cycle_service_level_baseline,
  cost_savings = total_inventory_cost_baseline - total_inventory_cost_improved,
  cost_savings_pct = ratio_pct(cost_savings, total_inventory_cost_baseline),
  baseline_meets = coalesce(cycle_service_level_baseline >= service_target, FALSE),
  improved_meets = coalesce(cycle_service_level_improved >= service_target, FALSE),
  recommended_model = case_when(
    baseline_meets & improved_meets & cost_savings > 1e-8 ~ "improved",
    baseline_meets ~ "baseline",
    improved_meets ~ "improved",
    is.na(cycle_service_level_baseline) | is.na(cycle_service_level_improved) ~ "not_evaluable",
    TRUE ~ "needs_improvement"
  )
  ) %>%
  left_join(
  select(
    model_items,
    item_id,
    cat_id,
    abc_xyz_grade,
    selected_feature,
    order_qty,
    ss_baseline,
    rop_baseline
  ),
  by = "item_id"
  ) %>%
  mutate(
  recommended_order_qty = if_else(recommended_model %in% c("baseline", "improved"), order_qty, NA_real_),
  recommended_ss = if_else(recommended_model == "baseline", ss_baseline, NA_real_),
  recommended_rop = if_else(recommended_model == "baseline", rop_baseline, NA_real_)
  )

# 권장 모형의 일별 재고 기준 저장
recommended_policy <- inventory_policy %>%
  inner_join(select(model_comparison, item_id, recommended_model), by = "item_id") %>%
  filter(recommended_model %in% c("baseline", "improved")) %>%
  transmute(
  item_id,
  date,
  recommended_model,
  order_qty,
  safety_stock = if_else(recommended_model == "baseline", ss_baseline, ss_improved),
  reorder_point = if_else(recommended_model == "baseline", rop_baseline, rop_improved)
  )

# ============================================================================
# 집계는 상품-일, 수요량, 완료 주기 기준으로 가중 계산
# ============================================================================

aggregate_results <- function(x) x %>%
  summarise(
  item_count = n(),
  avg_inventory_per_item = mean(avg_inventory),
  order_count = sum(order_count),
  stockout_rate = ratio_pct(sum(stockout_days), sum(simulation_days)),
  fill_rate = ratio_pct(sum(total_fulfilled_demand), sum(total_demand)),
  cycle_service_level = ratio_pct(sum(successful_cycles), sum(completed_cycles)),
  total_inventory_cost = sum(total_inventory_cost),
  target_met_items = sum(cycle_service_level_item >= service_target, na.rm = TRUE),
  .groups = "drop"
  )

# ============================================================================
# 상품별 CSL은 집계 전 별도 이름으로 보존
# ============================================================================

summary_input <- simulation_summary %>%
  mutate(cycle_service_level_item = cycle_service_level)
performance_by_type <- bind_rows(
  aggregate_results(group_by(summary_input, model_type, abc_xyz_grade)),
  aggregate_results(group_by(summary_input, model_type)) %>%
    mutate(abc_xyz_grade = "ALL")
)

# ============================================================================
# 5-1. CSV UTF-8 저장
# ============================================================================


# 시각화 담당자 전달용 결과 목록
outputs <- list(
  item_stats = item_stats,
  feature_stats = feature_stats,
  inventory_policy = inventory_policy,
  simulation_daily = simulation_daily,
  simulation_summary = simulation_summary,
  model_comparison = model_comparison,
  recommended_policy = recommended_policy,
  performance_by_type = performance_by_type,
  abc_summary = abc_summary,
  feature_candidates = feature_candidates,
  data_quality = quality_summary,
  reference_basic_stats = basic_stats,
  reference_cat_summary = cat_summary
)
dir.create(result_dir, recursive = TRUE, showWarnings = FALSE)
walk(
  names(outputs),
  function(n) write_csv(outputs[[n]], file.path(result_dir, paste0(n, ".csv")), na = "")
)
message("완료: ", result_dir, " CSV ", length(outputs), "개")
