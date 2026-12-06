message("Stage 2: presentation figures and chart-level source data")
overall <- DATA$overall; items <- DATA$items; eligible <- DATA$eligible
baseline <- filter(overall, model_key == "baseline"); final <- filter(overall, model_key == "z_2326")
model_colours <- setNames(c(GRAY, rep("#9CB6D0", 4), BLUE), MODEL_LABELS)
model_colours["실험 4-2"] <- BLUE
common_test <- "CA_1 · 동일한 1,206개 상품 · 평가 2015.05.24–2016.05.22 (365일)"

abc_sum <- DATA$abc %>% group_by(abc_grade) %>% summarise(n = n(), revenue_pct = 100 * sum(rev_share), .groups = "drop")
a_n <- abc_sum$n[abc_sum$abc_grade == "A"]; b_n <- abc_sum$n[abc_sum$abc_grade == "B"]
p <- ggplot(DATA$abc, aes(revenue_rank, cum_share * 100)) +
  annotate("rect", xmin = 0, xmax = a_n, ymin = 0, ymax = 100, fill = BLUE, alpha = .065) +
  geom_hline(yintercept = c(80, 95), linetype = "dashed", colour = GRAY) +
  geom_vline(xintercept = c(a_n, a_n + b_n), linetype = "dotted", colour = GRAY) +
  geom_line(colour = BLUE, linewidth = 1.1) +
  annotate("text", x = c(550, 1690, 2640), y = c(26, 53, 72),
    label = paste0(abc_sum$abc_grade, "등급\n", num(abc_sum$n), "개 · 매출 ", num(abc_sum$revenue_pct, 2), "%"),
    family = FONT, size = 4.5, colour = INK, lineheight = 1.2) +
  scale_y_continuous(breaks = c(0, 20, 40, 60, 80, 95, 100), limits = c(0, 103)) +
  scale_x_continuous(breaks = c(0, 1000, 2000, 3049), labels = scales::label_comma()) +
  labs(x = "학습 매출 순위 (상품 수)", y = "누적 매출 비중 (%)") + base_theme(13)
save_figure("C01_abc", sprintf("상품 %.1f%%가 학습 매출의 약 80%%를 차지한다", 100 * a_n / nrow(items)),
  "학습 2014.05.24–2015.05.23 · 전체 3,049개 → A등급 1,226개 → 가격 등 유효 조건을 충족한 1,206개",
  list(p), DATA$abc, "original/item_stats.csv; abc_summary.csv",
  "출처: 학습기간 item_stats · 누적 매출 ≤80%는 A, ≤95%는 B · 전체기간·평가기간 ABC와 구분")

daily <- DATA$daily_examples %>% filter(has_price)
reps <- DATA$distribution_reps %>% mutate(panel = paste0(abc_xyz_grade, " | ", item_id,
  "\n평균 ", num(mean_sales, 2), " · CV ", num(cv_sales, 2), " · n=", active_days))
daily <- daily %>% left_join(select(reps, item_id, panel), by = "item_id")
histogram <- daily %>% count(item_id, panel, abc_xyz_grade, sales, name = "days") %>%
  group_by(item_id) %>% mutate(frequency_pct = 100 * days / sum(days)) %>% ungroup()
p <- ggplot(histogram, aes(sales, frequency_pct)) + geom_col(fill = BLUE, width = .9) +
  geom_vline(data = reps, aes(xintercept = mean_sales, linetype = "평균"), colour = ORANGE, linewidth = .8) +
  scale_linetype_manual(values = c("평균" = "dashed")) +
  facet_wrap(~panel, nrow = 1, scales = "free_x") +
  scale_y_continuous(expand = expansion(mult = c(0, .08)), labels = scales::label_number(suffix = "%")) +
  labs(x = "하루 판매량 (개, 1개 단위 구간)", y = "유효 관측일 비중") + base_theme(12)
save_figure("C02_daily_histograms", "실제 일별 판매량의 모양과 상대적 변동성은 상품마다 다르다",
  "학습기간의 가격 정보가 있는 날 · 유형별 평균·CV 중심에 가까운 상품을 학습 통계만으로 선정",
  list(p), histogram, "data/sales_train_evaluation_CA_1.csv; calendar.csv; sell_prices_CA_1.csv; original/item_stats.csv",
  "점선=상품별 평균 · 분포 모양을 보기 위해 패널별 가로축 범위가 다름 · 세 상품 사례이며 유형 전체를 대표한다고 단정하지 않음")

daily <- daily %>% mutate(item_label = factor(paste0(abc_xyz_grade, "\n", item_id), levels = paste0(reps$abc_xyz_grade, "\n", reps$item_id)))
box_labels <- daily %>% group_by(item_label) %>% summarise(mean_sales = mean(sales),
  sd_sales = sd(sales), cv = sd(sales) / mean(sales), max_sales = max(sales), .groups = "drop")
p <- ggplot(daily, aes(item_label, sales)) + geom_boxplot(fill = "#D9E5F0", colour = BLUE, width = .5,
    outlier.colour = GRAY, outlier.alpha = .6, outlier.size = 1.6) +
  geom_point(data = box_labels, aes(y = mean_sales, shape = "평균"), size = 3.5, colour = ORANGE) +
  scale_shape_manual(values = c("평균" = 18)) +
  geom_text(data = box_labels, aes(y = max_sales + 3, label = paste0("평균 ", num(mean_sales, 2),
    " · SD ", num(sd_sales, 2), " · CV ", num(cv, 2))), family = FONT, size = 4) +
  scale_y_continuous(expand = expansion(mult = c(.02, .15))) +
  labs(x = NULL, y = "하루 판매량 (개)") + base_theme(13)
save_figure("C03_daily_boxplots", "절대 판매량의 폭과 평균 대비 변동성(CV)을 함께 봐야 한다",
  "같은 세 상품의 실제 일별 기록 · 공통 세로축 · 학습기간 유효일 기준",
  list(p), daily, "C02와 동일한 원자료; original/item_stats.csv",
  "상자=중간 50%, 가운데 선=중앙값, 수염=1.5×IQR 범위, 점=범위 밖 관측, 주황 마름모=평균 · 이상치를 삭제하지 않음")

feature_names <- c(weekday = "요일", is_weekend = "평일·주말", is_event = "행사 여부", snap_CA = "SNAP 일정", month = "월", season = "계절")
feature_order <- list(weekday = c("Monday", "Tuesday", "Wednesday", "Thursday", "Friday", "Saturday", "Sunday"),
  is_weekend = c("FALSE", "TRUE"), is_event = c("FALSE", "TRUE"), snap_CA = c("0", "1"),
  month = as.character(1:12), season = c("Spring", "Summer", "Autumn", "Winter"))
feature_labels <- list(weekday = c("월", "화", "수", "목", "금", "토", "일"),
  is_weekend = c("평일", "주말"), is_event = c("일반일", "행사일"), snap_CA = c("비지정", "지정"),
  month = as.character(1:12), season = c("봄", "여름", "가을", "겨울"))
feat <- DATA$feature_summary %>% mutate(panel = factor(feature_names[feature], levels = unname(feature_names)))
feat$key <- paste(feat$feature, feat$feature_group, sep = ":")
keys <- unlist(map(names(feature_order), ~paste(.x, feature_order[[.x]], sep = ":")), use.names = FALSE)
labels <- setNames(unlist(feature_labels, use.names = FALSE), keys)
feat$key <- factor(feat$key, levels = keys)
p <- ggplot(feat, aes(key, mean_sales)) + geom_col(fill = BLUE, width = .65) +
  geom_text(aes(label = sprintf("%.2f", mean_sales)), vjust = -.4, family = FONT, size = 3.1) +
  facet_wrap(~panel, ncol = 3, scales = "free_x") + scale_x_discrete(labels = labels) +
  scale_y_continuous(limits = c(0, 4.1), breaks = 0:4, expand = c(0, 0)) +
  labs(x = NULL, y = "상품·일당 평균 판매량 (개)") + base_theme(11)
save_figure("C04_calendar_patterns", "주말 판매량은 높지만 모든 조건·상품이 같은 방향으로 움직이지는 않는다",
  "대상 1,206개 · 학습 유효일 · 조건별 총 판매량 ÷ 조건별 상품·일 수",
  list(p), feat %>% select(-key), "original/feature_stats.csv",
  "집단 평균은 상품별 효과나 인과관계를 뜻하지 않음 · SNAP은 달력상 사용 가능 일정 · 월·계절은 한 해의 관측", height = 8.3)

norm <- bind_rows(
  eligible %>% count(normality_result, name = "items") %>% transmute(period = "일별 판매량", result = normality_result, items),
  eligible %>% count(lt_normality_result, name = "items") %>% transmute(period = "비중첩 4일 합계", result = lt_normality_result, items)
) %>% mutate(percent = 100 * items / 1206,
  period = factor(period, levels = c("비중첩 4일 합계", "일별 판매량")),
  status = factor(if_else(result == "rejected", "기각", "기각되지 않음"), levels = c("기각되지 않음", "기각")))
p <- ggplot(norm, aes(percent, period, fill = status)) + geom_col(width = .48, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = paste0(num(items), "개\n", num(percent, 1), "%")), position = position_stack(vjust = .5, reverse = TRUE),
    family = FONT, colour = "white", size = 5) +
  scale_fill_manual(values = c("기각되지 않음" = BLUE, "기각" = ORANGE)) +
  scale_x_continuous(limits = c(0, 100), breaks = c(0, 25, 50, 75, 100)) +
  labs(x = "상품 비중 (%)", y = NULL) + base_theme(14)
save_figure("C05_normality", "일별 정규성은 전부 기각됐고, 4일 합계도 대부분 기각됐다",
  "유효 A등급 1,206개 · Shapiro–Wilk 검정 · 유의수준 0.05 · 학습기간",
  list(p), norm, "original/item_stats.csv",
  "4일 합계 187개(15.5%)는 기각되지 않음: 정규분포임의 증명은 아님 · 일간 독립성이나 미래 성과를 검증한 결과도 아님")

ov <- overall %>% mutate(model_axis = model_factor(model_label))
p_csl <- ggplot(ov, aes(csl, model_axis, colour = model_label)) +
  geom_vline(data = tibble::tibble(target = TARGET), aes(xintercept = target, linetype = "목표 95%"), colour = ORANGE) +
  scale_linetype_manual(values = c("목표 95%" = "dashed")) + geom_point(size = 3.5) +
  geom_text(aes(label = sprintf("%.2f", csl)), hjust = -.3, family = FONT, size = 3.5, colour = INK) +
  scale_colour_manual(values = model_colours, guide = "none") +
  scale_x_continuous(limits = c(80, 100), breaks = seq(80, 100, 5)) +
  labs(x = "주기 서비스수준 (%)", y = NULL, title = "주기 서비스수준 (%) · 점선은 목표 95%") + base_theme(11)
count_plot <- function(column, title) ggplot(ov, aes(.data[[column]], model_axis, fill = model_label)) +
  geom_col(width = .6) + geom_text(aes(label = num(.data[[column]])), hjust = -.15, family = FONT, size = 3.3) +
  scale_fill_manual(values = model_colours, guide = "none") +
  scale_x_continuous(labels = scales::label_comma(), expand = expansion(mult = c(0, .20))) +
  labs(x = title, y = NULL, title = title) + base_theme(10)
save_figure("C06_experiment_service", "보완 실험으로 서비스는 회복됐지만 전체 목표 95%에는 미달했다",
  common_test, list(p_csl, count_plot("stockout_item_days", "품절 상품·일 수 (상품·일)"), count_plot("lost_units", "미충족 수요 (개)")),
  overall, "각 실험 simulation_summary.csv; experiment_comparison.csv",
  "실험 4-1·4-2는 실험 3에서 안전계수를 달리한 비교 · 품절 상품·일, 미충족 수량, CSL의 분모는 서로 다름", layout = "three", height = 8.6)

cost_data <- ov %>% select(model_label, model_axis, ordering_cost, holding_cost, inventory_cost) %>%
  pivot_longer(c(ordering_cost, holding_cost), names_to = "component", values_to = "cost") %>%
  mutate(component = recode(component, ordering_cost = "주문비용", holding_cost = "재고유지비용"))
p_cost <- ggplot(cost_data, aes(cost, model_axis, fill = component)) + geom_col(width = .58) +
  geom_text(data = ov, aes(inventory_cost, model_axis, label = num(inventory_cost)), inherit.aes = FALSE,
    hjust = -.13, family = FONT, size = 3.5) + scale_fill_manual(values = c("주문비용" = GRAY, "재고유지비용" = BLUE)) +
  scale_x_continuous(labels = scales::label_number(scale = 1/1000, suffix = "천"), expand = expansion(mult = c(0, .23))) +
  labs(x = "주문 + 유지비용 (달러)", y = NULL, title = "비용 구성과 합계") + base_theme(11)
p_inv <- ggplot(ov, aes(mean_inventory, model_axis, colour = model_label)) + geom_point(size = 3.8) +
  geom_text(aes(label = num(mean_inventory, 2)), hjust = -.25, family = FONT, size = 4, colour = INK) +
  scale_colour_manual(values = model_colours, guide = "none") +
  scale_x_continuous(limits = c(0, 125), breaks = c(0, 25, 50, 75, 100, 125)) +
  labs(x = "상품당 평균 일말 재고 (개)", y = NULL, title = "평균재고의 절대 수준") + base_theme(11)
save_figure("C07_cost_inventory", sprintf("최종 후보는 기본 대비 비용 %.2f%%, 평균재고 %.2f%%가 늘었다",
  100 * (final$inventory_cost / baseline$inventory_cost - 1), 100 * (final$mean_inventory / baseline$mean_inventory - 1)),
  common_test, list(p_cost, p_inv), overall, "각 실험 simulation_summary.csv",
  "평균재고는 일말 보유재고 기준 · 비용에는 품절손실·매입·폐기비용이 포함되지 않음 · 경제적 최적 정책으로 단정할 수 없음", layout = "two")

types <- DATA$by_type %>% filter(model_key %in% c("baseline", "z_2326")) %>%
  mutate(type_y = match(abc_xyz_grade, c("AZ", "AY", "AX")),
    y = type_y + if_else(model_key == "baseline", -.13, .13),
    label = if_else(model_key == "baseline", "기본", "최종 후보"))
segments <- types %>% select(abc_xyz_grade, type_y, model_key, csl) %>% pivot_wider(names_from = model_key, values_from = csl)
p_type <- ggplot(types, aes(csl, y, colour = label, shape = label)) +
  geom_vline(data = tibble::tibble(target = TARGET), aes(xintercept = target, linetype = "목표 95%"), colour = ORANGE) +
  scale_linetype_manual(values = c("목표 95%" = "dashed")) +
  geom_segment(data = segments, aes(x = baseline, xend = z_2326, y = type_y - .13, yend = type_y + .13),
    inherit.aes = FALSE, colour = "#BCC8D4") + geom_point(size = 3) +
  geom_text(aes(label = num(csl, 2)), hjust = -.2, family = FONT, size = 3.6, show.legend = FALSE) +
  scale_colour_manual(values = c("기본" = GRAY, "최종 후보" = BLUE)) +
  scale_shape_manual(values = c("기본" = 16, "최종 후보" = 17)) +
  scale_y_continuous(breaks = 1:3, labels = c("AZ (761개)", "AY (428개)", "AX (17개)"), limits = c(.5, 3.5)) +
  scale_x_continuous(limits = c(75, 103), breaks = seq(75, 100, 5)) +
  labs(x = "완료 주기로 가중한 CSL (%)", y = NULL, title = "유형별 CSL · 점선=95%") + base_theme(11)
target_counts <- types %>% filter(model_key == "z_2326") %>%
  select(abc_xyz_grade, item_count, met, below, not_evaluable) %>%
  pivot_longer(c(met, below, not_evaluable), names_to = "status", values_to = "items") %>%
  mutate(percent = 100 * items/item_count, type = factor(abc_xyz_grade, levels = c("AZ", "AY", "AX")),
    status = factor(status, levels = c("met", "below", "not_evaluable")))
p_status <- ggplot(target_counts, aes(percent, type, fill = status)) +
  geom_col(width = .5, position = position_stack(reverse = TRUE)) +
  geom_text(data = filter(target_counts, status == "met"),
    aes(x = percent / 2, label = paste0(items, "/", item_count, "개\n", num(percent, 1), "%")),
    colour = "white", family = FONT, size = 4.1) +
  scale_fill_manual(values = c(met = BLUE, below = ORANGE, not_evaluable = "#D6DCE2"),
    labels = c(met = "달성", below = "미달", not_evaluable = "평가 불가"), drop = FALSE) +
  scale_x_continuous(limits = c(0, 100), breaks = c(0, 50, 100)) +
  labs(x = "전체 대상 상품 중 비중 (%)", y = NULL, title = "최종 후보의 상품별 목표 판정") + base_theme(11)
save_figure("C08_type_performance", "AZ의 서비스수준이 가장 낮고, 상품 달성률과 전체 CSL은 서로 다르다",
  "최종 후보: 달성 950개 · 미달 197개 · 평가 불가 59개 | 동일 평가기간, AX/AY/AZ 기준은 학습 CV",
  list(p_type, p_status), DATA$by_type, "simulation_summary.csv + original/item_stats.csv",
  "왼쪽은 완료 주기 기준, 오른쪽은 상품 수 기준 · AX는 17개로 작음 · 평가 불가는 완료 보충주기 없음 · CV의 인과효과를 뜻하지 않음", layout = "two")

case_names <- c(crossed_target = "기본 미달 → 최종 달성", still_below = "두 모형 모두 목표 미달", worsened = "최종 후보에서 성과 악화")
for (i in seq_len(nrow(DATA$case_reps))) {
  m <- DATA$case_reps[i, ]
  full <- filter(DATA$daily_cases, item_id == m$item_id)
  x <- filter(full, in_chart_window) %>% mutate(model = factor(if_else(model_type == "baseline", "기본", "최종 후보"), levels = c("기본", "최종 후보")))
  long <- x %>% select(item_id, date, model, ending_inventory, inventory_position, reorder_point) %>%
    pivot_longer(c(ending_inventory, inventory_position, reorder_point), names_to = "series", values_to = "quantity")
  p <- ggplot(long, aes(date, quantity, colour = series, linetype = series)) +
    geom_rect(data = filter(x, lost_sales > 0), aes(xmin = date - .45, xmax = date + .45, ymin = -Inf, ymax = Inf, fill = "품절일"),
      inherit.aes = FALSE, alpha = .14) +
    geom_line(linewidth = .7) +
    geom_point(data = filter(x, ordered_qty > 0), aes(date, inventory_position, shape = "발주"), inherit.aes = FALSE,
      size = 3, stroke = 1, colour = INK) +
    geom_point(data = filter(x, received_qty > 0), aes(date, ending_inventory, shape = "입고"), inherit.aes = FALSE,
      size = 2.5, colour = INK) +
    facet_wrap(~model, ncol = 1, labeller = as_labeller(setNames(paste(m$item_id, c("기본", "최종 후보"), sep = " · "), c("기본", "최종 후보")))) +
    scale_shape_manual(values = c("발주" = 1, "입고" = 17)) +
    scale_fill_manual(values = c("품절일" = ORANGE)) +
    scale_colour_manual(values = c(ending_inventory = GRAY, inventory_position = BLUE, reorder_point = ORANGE),
      labels = c(ending_inventory = "일말 보유재고", inventory_position = "발주 전 재고위치", reorder_point = "재주문점")) +
    scale_linetype_manual(values = c(ending_inventory = "dotted", inventory_position = "solid", reorder_point = "dashed"),
      labels = c(ending_inventory = "일말 보유재고", inventory_position = "발주 전 재고위치", reorder_point = "재주문점")) +
    guides(colour = guide_legend(order = 1), linetype = guide_legend(order = 1),
      shape = guide_legend(order = 2), fill = guide_legend(order = 3, override.aes = list(alpha = .3))) +
    scale_x_date(date_breaks = "1 week", date_labels = "%Y-%m-%d") +
    labs(x = "평가기간 중 동일한 56일", y = "수량 (개)") + base_theme(11)
  id <- paste0("C09", letters[i], "_", m$example_role)
  save_figure(id, paste0(m$item_id, " | ", case_names[m$example_role]),
    paste0("연간 CSL ", num(m$cycle_service_level_baseline, 2), "% → ", num(m$cycle_service_level_improved, 2),
      "% · 미충족량 ", num(m$total_lost_sales_baseline), " → ", num(m$total_lost_sales_improved),
      "개 · 확대 기간 ", m$window_start, "~", m$window_end),
    list(p), full, "z_2326/simulation_daily.csv; model_comparison.csv",
    "○=발주, ▲=입고, 주황 음영=품절일 · 재고위치=보유+입고예정(발주 전) · 성과 유형을 설명하는 사후 선정 사례; 전체 효과로 일반화 금지", height = 8.2)
}
# Presentation sections 7-3 and 7-4: the same item links changing policy to stock movement.
operation <- DATA$operation_daily %>% mutate(model = factor(
  if_else(model_type == "baseline", "기본 모형", "최종 후보 · 실험 4-2"),
  levels = c("기본 모형", "최종 후보 · 실험 4-2")))
operation_base <- filter(DATA$operation_summary, model_type == "baseline")
operation_final <- filter(DATA$operation_summary, model_type == "improved")
operation_q <- DATA$policies %>% filter(item_id == DATA$operation_item, model_key == "baseline") %>% pull(order_qty)
policy_window <- filter(operation, date < TEST_START + 35) %>%
  select(item_id, date, model_type, model, reorder_point, safety_stock) %>%
  pivot_longer(c(reorder_point, safety_stock), names_to = "metric", values_to = "quantity") %>%
  mutate(metric = factor(metric, levels = c("reorder_point", "safety_stock"),
    labels = c("재주문점 ROP", "안전재고 SS")))
operation_colours <- c("기본 모형" = GRAY, "최종 후보 · 실험 4-2" = BLUE)
p_policy <- ggplot(policy_window, aes(date, quantity, colour = model, linetype = model)) +
  geom_line(linewidth = .85) +
  facet_wrap(~metric, ncol = 1, scales = "free_y") +
  scale_colour_manual(values = operation_colours) +
  scale_linetype_manual(values = c("기본 모형" = "dashed", "최종 후보 · 실험 4-2" = "solid")) +
  scale_x_date(date_breaks = "1 week", date_labels = "%Y-%m-%d", expand = expansion(mult = .015)) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, .08))) +
  labs(x = paste0(DATA$operation_item, " · 평가 시작일부터 35일"), y = "재고 기준 (개)") + base_theme(12)
save_figure("C10_daily_policy", "기본 재고 기준은 고정되고 최종 후보의 기준은 요일에 따라 바뀐다",
  paste0(DATA$operation_item, " · AX · 선택 특성: 요일 · ", TEST_START, "~", TEST_START + 34,
    " · 기본 ROP ", operation_base$rop_min, "개 / 최종 ROP ", operation_final$rop_min, "~", operation_final$rop_max,
    "개 · 기본 SS ", operation_base$ss_min, "개 / 최종 SS ", operation_final$ss_min, "~", operation_final$ss_max, "개 (연간 범위)"),
  list(p_policy), policy_window, "z_2326/simulation_daily.csv; inventory_policy.csv; original/item_stats.csv",
  "발표 자료 7-2의 상품을 연결한 사례 · 첫 35일의 실제 정책값이며 두 지표 패널의 세로축 범위가 다름 · 연간 성과는 별도 평가 · 특성 반영과 z 변경이 함께 적용되어 순수한 특성 효과로 해석할 수 없음",
  height = 8)

inventory_lines <- operation %>% select(item_id, date, model, ending_inventory, reorder_point, safety_stock) %>%
  pivot_longer(c(ending_inventory, reorder_point, safety_stock), names_to = "series", values_to = "quantity")
p_path <- ggplot(inventory_lines, aes(date, quantity, colour = series, linetype = series)) +
  geom_line(linewidth = .7) +
  geom_point(data = filter(operation, ordered_qty > 0), aes(date, ending_inventory, shape = "발주일"),
    inherit.aes = FALSE, size = 2.5, stroke = .8, colour = INK) +
  geom_point(data = filter(operation, received_qty > 0), aes(date, ending_inventory, shape = "입고일"),
    inherit.aes = FALSE, size = 2.4, colour = INK) +
  facet_wrap(~model, ncol = 1) +
  scale_colour_manual(values = c(ending_inventory = BLUE, reorder_point = GRAY, safety_stock = ORANGE),
    breaks = c("ending_inventory", "reorder_point", "safety_stock"),
    labels = c("일말 보유재고", "재주문점 ROP", "안전재고 SS")) +
  scale_linetype_manual(values = c(ending_inventory = "solid", reorder_point = "dashed", safety_stock = "dotted"),
    breaks = c("ending_inventory", "reorder_point", "safety_stock"),
    labels = c("일말 보유재고", "재주문점 ROP", "안전재고 SS")) +
  scale_shape_manual(values = c("발주일" = 1, "입고일" = 17)) +
  guides(colour = guide_legend(order = 1), linetype = guide_legend(order = 1), shape = guide_legend(order = 2)) +
  scale_x_date(date_breaks = "2 months", date_labels = "%Y-%m", expand = expansion(mult = .01)) +
  scale_y_continuous(limits = c(0, NA), labels = scales::label_comma(), expand = expansion(mult = c(0, .06))) +
  labs(x = paste0(DATA$operation_item, " · ", TEST_START, "~", TEST_END, " (365일)"), y = "수량 (개)") + base_theme(12)
save_figure("C11_inventory_path", "같은 주문단위에서도 발주 날짜가 달라져 재고 경로와 평균재고가 달라진다",
  paste0(DATA$operation_item, " · Q ", num(operation_q), "개 · 연간 평균재고 ", num(operation_base$mean_inventory, 2),
    "→", num(operation_final$mean_inventory, 2), "개 · 품절 상품·일 ", operation_base$stockout_days, "→",
    operation_final$stockout_days, " · CSL ", num(operation_base$cycle_service_level, 2), "→",
    num(operation_final$cycle_service_level, 2), "% · 비용 $", num(operation_base$total_inventory_cost, 2), "→$",
    num(operation_final$total_inventory_cost, 2)),
  list(p_path), operation, "z_2326/simulation_daily.csv; simulation_summary.csv; model_comparison.csv",
  paste0("두 패널은 동일한 날짜·세로축 · 기호는 발주일/입고일의 일말 재고 위치 · 발주 판단은 보유+입고예정량인 재고위치로 수행 · 각 모형 발주 ",
    operation_base$order_count, "/", operation_final$order_count, "회, 기간 내 입고 ", operation_base$receipt_count, "/", operation_final$receipt_count,
    "회 · 이 상품은 두 모형 모두 품절 0일이므로 품절 감소 사례로 해석하지 않음"), height = 8.6)

jsonlite::write_json(figure_index, file.path(META_DIR, "figure_index.json"), pretty = TRUE, auto_unbox = TRUE)
message("Figures complete: ", length(figure_index), if (DEMO_MODE) " PNG" else " PNG + SVG pairs")
