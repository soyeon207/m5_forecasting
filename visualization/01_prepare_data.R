message("Stage 1: source definitions, complete item tables and weighted summaries")
items <- read_result("original", "item_stats")
eligible <- filter(items, eligible)
verify("unique_all_items", !anyDuplicated(items$item_id) && nrow(items) == 3049)
verify("analysis_population", nrow(eligible) == 1206 && sum(items$abc_grade == "A") == 1226)
verify("eligibility_exclusions", sum(items$abc_grade == "A" & !items$eligible) == 20)
save_table(items %>% mutate(train_start = TRAIN_START, train_end = TRAIN_END), "T01_item_statistics")
abc <- items %>% arrange(desc(revenue_1y), item_id) %>% mutate(revenue_rank = row_number()) %>%
  select(item_id, dept_id, cat_id, revenue_rank, revenue_1y, rev_share, cum_share, abc_grade, eligible, exclusion_reason)
save_table(abc, "T02_abc_grades")
normality <- items %>% filter(abc_grade == "A") %>% select(item_id, eligible, exclusion_reason,
  active_days, shapiro_p_value, normality_result, lt_sample_count, lt_shapiro_p_value,
  lt_normality_result, mean_sales, sd_sales, cv_sales, abc_xyz_grade) %>%
  mutate(test_scope = if_else(eligible, "tested_eligible_A", "excluded_before_testing"), alpha = .05)
verify("normality_population", nrow(normality) == 1226 && sum(normality$eligible) == 1206)
save_table(normality, "T03_normality")

performance <- map_dfr(unique(EXPERIMENTS$experiment), function(ex) {
  read_result(ex, "simulation_summary") %>% mutate(experiment = ex, .before = 1)
}) %>% inner_join(EXPERIMENTS, by = c("experiment", "model_type")) %>%
  left_join(eligible %>% select(item_id, train_mean_sales = mean_sales, train_sd_sales = sd_sales,
    train_cv = cv_sales, zero_sales_ratio, lt_normality_result), by = "item_id") %>%
  mutate(target_status = case_when(is.na(cycle_service_level) ~ "not_evaluable",
    cycle_service_level >= TARGET ~ "met", TRUE ~ "below"))
verify("item_performance_keys", nrow(performance) == 1206 * 6 && !anyDuplicated(performance[c("model_key", "item_id")]))
verify("evaluation_days", all(performance$simulation_days == 365))
verify("target_status_partition", all(performance$target_status %in% c("met", "below", "not_evaluable")))
save_table(performance, "T05_item_performance")
aggregate_metrics <- function(x) x %>% summarise(
  item_count = n(), item_days = sum(simulation_days), total_demand = sum(total_demand),
  fulfilled_units = sum(total_fulfilled_demand), lost_units = sum(total_lost_sales),
  stockout_item_days = sum(stockout_days), stockout_rate = pct(sum(stockout_days), sum(simulation_days)),
  fill_rate = pct(sum(total_fulfilled_demand), sum(total_demand)),
  median_completed_cycles = median(completed_cycles),
  completed_cycles = sum(completed_cycles), successful_cycles = sum(successful_cycles),
  csl = pct(sum(successful_cycles), sum(completed_cycles)),
  mean_inventory = mean(avg_inventory), order_count = sum(order_count),
  ordering_cost = sum(total_ordering_cost), holding_cost = sum(total_holding_cost),
  inventory_cost = sum(total_inventory_cost), met = sum(target_status == "met"),
  below = sum(target_status == "below"), not_evaluable = sum(target_status == "not_evaluable"),
  target_met_pct_all = 100 * mean(target_status == "met"),
  train_mean_cv = mean(train_cv), .groups = "drop")
overall <- aggregate_metrics(group_by(performance, model_key, model_label)) %>%
  arrange(match(model_label, MODEL_LABELS)) %>% mutate(target_gap_pp = TARGET - csl)
by_type <- aggregate_metrics(group_by(performance, model_key, model_label, abc_xyz_grade))
by_normality <- aggregate_metrics(group_by(performance, model_key, model_label, lt_normality_result))
saved_performance <- read_source(file.path(SOURCE, "experiment_comparison.csv")) %>%
  filter(abc_xyz_grade == "ALL") %>% arrange(match(model_label, EXPERIMENTS$model_key))
verify("weighted_csl_matches_saved", near_all(overall$csl, saved_performance$cycle_service_level))
verify("cost_matches_saved", near_all(overall$inventory_cost, saved_performance$total_inventory_cost, 1e-6))
verify("target_counts_match_saved", all(overall$met == saved_performance$target_met_items))
verify("aggregate_status_partition", all(overall$met + overall$below + overall$not_evaluable == overall$item_count))
cycle_medians <- performance %>% group_by(model_key) %>% summarise(expected = median(completed_cycles), .groups = "drop")
verify("cycle_medians_not_aggregate_totals", all(left_join(overall, cycle_medians, by = "model_key")$median_completed_cycles == left_join(overall, cycle_medians, by = "model_key")$expected))
type_reference <- read_source(file.path(SOURCE, "experiment_comparison.csv")) %>%
  filter(abc_xyz_grade != "ALL") %>% transmute(model_key = model_label, abc_xyz_grade,
    saved_csl = cycle_service_level, saved_cost = total_inventory_cost, saved_met = target_met_items)
type_check <- left_join(by_type, type_reference, by = c("model_key", "abc_xyz_grade"))
verify("type_metrics_match_saved", nrow(type_check) == 18 && near_all(type_check$csl, type_check$saved_csl) &&
  near_all(type_check$inventory_cost, type_check$saved_cost, 1e-6) && all(type_check$met == type_check$saved_met))
save_table(overall, "T06_experiment_performance")
save_table(by_type, "T07_type_performance")
save_table(by_normality, "T08_normality_performance")

policies <- map_dfr(unique(EXPERIMENTS$experiment), function(ex) {
  p <- read_result(ex, "inventory_policy", col_select = c(item_id, date, selected_feature,
    order_qty, ss_baseline, rop_baseline, ss_improved, rop_improved))
  verify(paste0("policy_keys_", ex), nrow(p) == 1206 * 365 && !anyDuplicated(p[c("item_id", "date")]))
  verify(paste0("policy_dates_", ex), min(p$date) == TEST_START && max(p$date) == TEST_END)
  if (ex %in% c("ss_floor", "z_1960", "z_2326")) verify(paste0("ss_floor_", ex), all(p$ss_improved >= p$ss_baseline))
  out <- p %>% group_by(item_id, selected_feature) %>% summarise(
    order_qty = first(order_qty), ss_min = min(ss_improved), ss_max = max(ss_improved),
    rop_min = min(rop_improved), rop_max = max(rop_improved), .groups = "drop") %>%
    mutate(model_key = ex, model_label = EXPERIMENTS$model_label[match(ex, EXPERIMENTS$model_key)])
  if (ex == "original") out <- bind_rows(out, p %>% group_by(item_id) %>% summarise(
    order_qty = first(order_qty), ss_min = first(ss_baseline), ss_max = first(ss_baseline),
    rop_min = first(rop_baseline), rop_max = first(rop_baseline), .groups = "drop") %>%
    mutate(selected_feature = "fixed", model_key = "baseline", model_label = "기본"))
  out
}) %>% left_join(eligible %>% select(item_id, abc_xyz_grade, mean_price, annual_demand), by = "item_id") %>%
  mutate(holding_cost_per_unit_year = mean_price * .20,
    eoq_unrounded = sqrt(2 * annual_demand * 10 / holding_cost_per_unit_year),
    evaluation_start = TEST_START, evaluation_end = TEST_END,
    range_definition = "min/max_over_365_daily_policies_not_a_fixed_reorder_point")
verify("complete_inventory_table", nrow(policies) == 1206 * 6 && !anyDuplicated(policies[c("model_key", "item_id")]))
verify("eoq_rounding", all(policies$order_qty == ceiling(policies$eoq_unrounded)))
save_table(policies, "T04_inventory_parameters")

feature_stats <- read_result("original", "feature_stats")
feature_summary <- feature_stats %>% group_by(feature, feature_group) %>% summarise(
  observed_item_days = sum(day_count), sales_sum = sum(mean_sales * day_count),
  mean_sales = sales_sum / observed_item_days, .groups = "drop")
feature_selection <- performance %>% filter(model_type == "improved") %>%
  count(model_key, model_label, selected_feature, name = "item_count")
save_table(feature_summary, "T11_feature_summary")
save_table(feature_selection, "T12_feature_selection")
recommendations <- read_result("z_2326", "model_comparison")
verify("recommendation_all_items", nrow(recommendations) == 1206 && !anyDuplicated(recommendations$item_id))
save_table(recommendations, "T09_recommendations")

# Distribution examples are chosen only from training statistics, before seeing outcomes.
distribution_reps <- eligible %>% group_by(abc_xyz_grade) %>% mutate(
  selection_score = abs(log(mean_sales / median(mean_sales))) + abs(cv_sales - median(cv_sales))) %>%
  arrange(selection_score, item_id, .by_group = TRUE) %>% slice_head(n = 1) %>% ungroup() %>%
  mutate(selection_rule = "min_abs_log_mean_ratio_plus_abs_cv_distance_to_group_medians",
    example_role = "training_distribution")
cal <- read_source("data/calendar.csv") %>% mutate(date = as.Date(date))
train_cal <- filter(cal, date >= TRAIN_START, date <= TRAIN_END)
sales <- read_source("data/sales_train_evaluation_CA_1.csv",
  col_select = all_of(c("item_id", train_cal$d))) %>% filter(item_id %in% distribution_reps$item_id)
prices <- read_source("data/sell_prices_CA_1.csv") %>%
  filter(store_id == "CA_1", item_id %in% distribution_reps$item_id)
daily_examples <- sales %>% pivot_longer(-item_id, names_to = "d", values_to = "sales") %>%
  left_join(select(train_cal, d, date, wm_yr_wk), by = "d") %>%
  left_join(select(prices, item_id, wm_yr_wk, sell_price), by = c("item_id", "wm_yr_wk")) %>%
  mutate(has_price = !is.na(sell_price)) %>%
  left_join(select(distribution_reps, item_id, abc_xyz_grade, mean_sales, sd_sales, cv_sales), by = "item_id")
example_stats <- daily_examples %>% filter(has_price) %>% group_by(item_id) %>%
  summarise(raw_mean = mean(sales), raw_sd = sd(sales), days = n(), .groups = "drop") %>%
  left_join(distribution_reps, by = "item_id")
verify("raw_example_statistics", near_all(example_stats$raw_mean, example_stats$mean_sales) && near_all(example_stats$raw_sd, example_stats$sd_sales))
verify("raw_example_valid_days", all(example_stats$days == example_stats$active_days))

# Outcome-selected cases illustrate categories, not the typical causal effect.
choose_case <- function(x, label, reason) {
  verify(paste0("case_pool_", label), nrow(x) > 0)
  x %>% mutate(selection_score = abs(csl_increase_pp - median(csl_increase_pp))) %>%
    arrange(selection_score, item_id) %>% slice_head(n = 1) %>%
    mutate(example_role = label, selection_rule = reason, candidate_count = nrow(x))
}
case_reps <- bind_rows(
  choose_case(filter(recommendations, !baseline_meets, improved_meets,
    !is.na(cycle_service_level_baseline)), "crossed_target", "median_CSL_gain_among_baseline_below_final_met"),
  choose_case(filter(recommendations, cycle_service_level_baseline < TARGET,
    cycle_service_level_improved < TARGET), "still_below", "median_CSL_gain_among_both_evaluable_below"),
  choose_case(filter(recommendations, csl_increase_pp < 0,
    total_lost_sales_improved > total_lost_sales_baseline), "worsened", "median_CSL_change_among_CSL_and_lost_units_worsened")
)
# Keep the presentation document's section 7-2 example for the 7-3/7-4 walkthrough.
# This fixed example explains operation; it is not selected to represent all items.
operation_item <- "FOODS_3_252"
selected_daily <- read_result("z_2326", "simulation_daily", col_select = c(item_id, model_type, date,
  actual_demand, fulfilled_demand, lost_sales, ending_inventory, inventory_position, reorder_point,
  safety_stock, ordered_qty, received_qty, on_order_inventory, expected_arrival_date)) %>%
  filter(item_id %in% c(case_reps$item_id, operation_item)) %>% mutate(date = as.Date(date))
daily_cases <- filter(selected_daily, item_id %in% case_reps$item_id)
operation_daily <- filter(selected_daily, item_id == operation_item) %>% arrange(model_type, date)
verify("operation_annual_coverage", nrow(operation_daily) == 365 * 2 &&
  !anyDuplicated(operation_daily[c("model_type", "date")]) &&
  setequal(operation_daily$model_type, c("baseline", "improved")) &&
  all(count(operation_daily, model_type)$n == 365) &&
  min(operation_daily$date) == TEST_START && max(operation_daily$date) == TEST_END)
operation_summary <- operation_daily %>% group_by(item_id, model_type) %>% summarise(
  mean_inventory = mean(ending_inventory), lost_units = sum(lost_sales),
  stockout_days = sum(lost_sales > 0), order_count = sum(ordered_qty > 0),
  receipt_count = sum(received_qty > 0), ss_min = min(safety_stock), ss_max = max(safety_stock),
  rop_min = min(reorder_point), rop_max = max(reorder_point), .groups = "drop") %>%
  mutate(model_key = if_else(model_type == "baseline", "baseline", "z_2326")) %>%
  left_join(performance %>% filter(item_id == operation_item, model_key %in% c("baseline", "z_2326")) %>%
    select(item_id, model_key, cycle_service_level, completed_cycles, total_inventory_cost,
      saved_inventory = avg_inventory, saved_lost_units = total_lost_sales,
      saved_stockout_days = stockout_days, saved_order_count = order_count), by = c("item_id", "model_key"))
verify("operation_summary_matches_saved", near_all(operation_summary$mean_inventory, operation_summary$saved_inventory) &&
  near_all(operation_summary$lost_units, operation_summary$saved_lost_units) &&
  all(operation_summary$stockout_days == operation_summary$saved_stockout_days) &&
  all(operation_summary$order_count == operation_summary$saved_order_count))
operation_ranges <- operation_summary %>% inner_join(
  policies %>% filter(item_id == operation_item, model_key %in% c("baseline", "z_2326")),
  by = c("item_id", "model_key"), suffix = c("_daily", "_policy"))
verify("operation_policy_ranges", nrow(operation_ranges) == 2 &&
  all(operation_ranges$ss_min_daily == operation_ranges$ss_min_policy) &&
  all(operation_ranges$ss_max_daily == operation_ranges$ss_max_policy) &&
  all(operation_ranges$rop_min_daily == operation_ranges$rop_min_policy) &&
  all(operation_ranges$rop_max_daily == operation_ranges$rop_max_policy))
operation_orders <- operation_daily %>% filter(ordered_qty > 0)
operation_receipts <- operation_daily %>% filter(received_qty > 0) %>%
  select(model_type, arrival_date = date, received_qty)
scheduled <- operation_orders %>% filter(expected_arrival_date <= TEST_END) %>%
  transmute(model_type, arrival_date = expected_arrival_date, ordered_qty) %>%
  full_join(operation_receipts, by = c("model_type", "arrival_date"))
verify("operation_order_arrivals", all(as.integer(operation_orders$expected_arrival_date - operation_orders$date) == 4) &&
  !anyNA(scheduled) && all(scheduled$ordered_qty == scheduled$received_qty))
save_table(operation_daily, "T14_operation_daily_full_year")
case_windows <- map_dfr(case_reps$item_id, function(id) {
  x <- filter(daily_cases, item_id == id)
  loss <- x %>% select(date, model_type, lost_sales) %>% pivot_wider(names_from = model_type, values_from = lost_sales) %>%
    filter(baseline != improved) %>% arrange(date)
  anchor <- if (nrow(loss)) loss$date[1] else min(x$date[x$ordered_qty > 0])
  begin <- max(TEST_START, min(anchor - 14, TEST_END - 55))
  tibble::tibble(item_id = id, anchor_date = anchor,
    anchor_reason = if (nrow(loss)) "first_day_with_different_lost_units" else "first_order_when_no_loss_difference",
    window_start = begin, window_end = begin + 55)
})
case_reps <- left_join(case_reps, case_windows, by = "item_id")
daily_cases <- left_join(daily_cases, select(case_reps, item_id, example_role, window_start, window_end), by = "item_id") %>%
  mutate(in_chart_window = date >= window_start & date <= window_end)
verify("case_annual_coverage", nrow(daily_cases) == 3 * 365 * 2 && !anyDuplicated(daily_cases[c("item_id", "model_type", "date")]))
verify("same_case_window", all(count(filter(daily_cases, in_chart_window), item_id, model_type)$n == 56))
reps <- bind_rows(distribution_reps %>% select(item_id, abc_xyz_grade, example_role, selection_rule,
  selection_score, mean_sales, sd_sales, cv_sales), case_reps %>% select(item_id, abc_xyz_grade,
    example_role, selection_rule, selection_score, candidate_count, anchor_date, anchor_reason, window_start, window_end))
save_table(reps, "T10_representatives")
save_table(daily_cases, "T13_case_daily_full_year")

manifest <- tibble::tibble(path = source_paths, md5 = unname(tools::md5sum(source_paths)),
  bytes = file.info(source_paths)$size)
write_csv(manifest, file.path(META_DIR, "source_manifest.csv"))
write_csv(EXPERIMENTS, file.path(META_DIR, "model_dictionary.csv"))
writeLines(capture.output(sessionInfo()), file.path(META_DIR, "session_info.txt"))
DATA <- list(source = SOURCE, items = items, eligible = eligible, abc = abc, normality = normality,
  performance = performance, overall = overall, by_type = by_type, by_normality = by_normality,
  policies = policies, feature_summary = feature_summary, feature_selection = feature_selection,
  recommendations = recommendations, distribution_reps = distribution_reps, daily_examples = daily_examples,
  case_reps = case_reps, daily_cases = daily_cases,
  operation_item = operation_item, operation_daily = operation_daily, operation_summary = operation_summary,
  checks = checks)
saveRDS(DATA, file.path(OUT, ".cache", "prepared.rds"))
message("Prepared complete item tables; checks passed: ", nrow(checks))
