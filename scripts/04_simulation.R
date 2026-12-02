# ============================================================================
# 4-1~4-2. 공통 일별 시뮬레이션
# ============================================================================

simulate_item <- function(demand, dates, has_price, q, ss, rop, initial, daily_h, model_type, item_id) {
  n <- length(demand);
  delay <- lead_time + 1L
  arrivals <- numeric(n + delay);
  pending <- 0;
  stock <- initial
  beginning <- received <- available <- fulfilled <- lost <- ending <- on_order <- ip <- ordered <- batches <- after <- numeric(n)
  for (t in seq_len(n)) {
    beginning[t] <- stock;
    received[t] <- arrivals[t];
    pending <- pending - received[t]
    available[t] <- stock + received[t];
    fulfilled[t] <- min(available[t], demand[t]);
    lost[t] <- demand[t] - fulfilled[t]
    stock <- available[t] - fulfilled[t];
    ending[t] <- stock;
    on_order[t] <- pending;
    ip[t] <- stock + pending
    if (ip[t] <= rop[t]) {
      batches[t] <- floor((rop[t] - ip[t]) / q) + 1;
      ordered[t] <- batches[t] * q
      arrivals[t + delay] <- arrivals[t + delay] + ordered[t];
      pending <- pending + ordered[t]
    }
    after[t] <- pending
  }
  stopifnot(
    all(ending >= 0),
    all(on_order >= 0),
    initial + sum(received) == sum(fulfilled) + stock,
    sum(demand) == sum(fulfilled) + sum(lost),
    sum(ordered) == sum(received) + pending
  )
  tibble(
    item_id = item_id,
    model_type = model_type,
    date = dates,
    has_price = has_price,
    initial_inventory = initial,
    beginning_inventory = beginning,
    received_qty = received,
    available_inventory = available,
    actual_demand = demand,
    fulfilled_demand = fulfilled,
    lost_sales = lost,
    ending_inventory = ending,
    stockout_flag = lost > 0,
    safety_stock = ss,
    reorder_point = rop,
    on_order_inventory = on_order,
    inventory_position = ip,
    order_qty = q,
    order_batch_count = batches,
    ordered_qty = ordered,
    reorder_flag = ordered > 0,
    expected_arrival_date = if_else(ordered > 0, dates + delay, as.Date(NA)),
    on_order_after = after,
    inventory_position_after = ending + after,
    daily_ordering_cost = if_else(ordered > 0, order_cost, 0),
    daily_holding_cost = ending * daily_h
  )
}

# 상품별 검증 데이터 분리
test_split <- split(test_a, test_a$item_id)
policy_split <- split(inventory_policy, inventory_policy$item_id)

# 동일한 초기 조건으로 두 모형 실행
simulation_daily <- map_dfr(seq_len(nrow(model_items)), function(i) {
    m <- model_items[i, ];
    id <- m$item_id[[1]];
    d <- arrange(test_split[[id]], date);
    p <- arrange(policy_split[[id]], date)
    stopifnot(identical(d$date, p$date))
    run <- function(ss, rop, type) simulate_item(
      d$sales,
      d$date,
      d$has_price,
      m$order_qty,
      ss,
      rop,
      m$order_qty + m$ss_baseline,
      m$daily_holding_cost,
      type,
      id
    )
    bind_rows(
      run(p$ss_baseline, p$rop_baseline, "baseline"),
      run(p$ss_improved, p$rop_improved, "improved")
    )
})
