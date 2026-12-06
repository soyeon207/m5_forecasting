# Compact tables for a live R demonstration. Full item-level data remain in results/.
message("시연용 핵심 결과표 정리")
inventory <- DATA$policies %>%
  filter(model_key %in% c("baseline", "z_2326"), item_id %in% DATA$distribution_reps$item_id) %>%
  arrange(abc_xyz_grade, match(model_key, c("baseline", "z_2326"))) %>%
  transmute(상품 = item_id, 유형 = abc_xyz_grade, 모형 = model_label,
    EOQ = round(eoq_unrounded, 2), 주문단위_Q = order_qty,
    안전재고_최소 = ss_min, 안전재고_최대 = ss_max, 재주문점_최소 = rop_min, 재주문점_최대 = rop_max)
performance <- DATA$overall %>% transmute(모형 = model_label, `CSL(%)` = round(csl, 2),
  `품절(상품·일)` = stockout_item_days, `미충족(개)` = lost_units,
  `평균재고(개)` = round(mean_inventory, 2), `비용($)` = round(inventory_cost, 2),
  목표달성 = met, 목표미달 = below, 평가불가 = not_evaluable)
by_type <- DATA$by_type %>% filter(model_key %in% c("baseline", "z_2326")) %>%
  arrange(abc_xyz_grade, match(model_key, c("baseline", "z_2326"))) %>%
  transmute(유형 = abc_xyz_grade, 모형 = model_label, 상품수 = item_count,
    `CSL(%)` = round(csl, 2), 목표달성 = met, 목표미달 = below, 평가불가 = not_evaluable)
by_normality <- DATA$by_normality %>% filter(model_key %in% c("baseline", "z_2326")) %>%
  arrange(lt_normality_result, match(model_key, c("baseline", "z_2326"))) %>%
  transmute(`4일합계_정규성` = if_else(lt_normality_result == "rejected", "기각", "비기각"),
    모형 = model_label, 상품수 = item_count, 평균학습_CV = round(train_mean_cv, 3),
    `CSL(%)` = round(csl, 2), 목표달성 = met, 목표미달 = below, 평가불가 = not_evaluable)
demo_tables <- list(inventory = inventory, performance = performance, by_type = by_type, by_normality = by_normality)
filenames <- c("01_inventory_parameters", "02_experiment_performance", "03_type_performance", "04_normality_performance")
for (i in seq_along(demo_tables))
  write_excel_csv(demo_tables[[i]], file.path(OUT, "tables", paste0(filenames[i], ".csv")), na = "")
cat("\n실험별 성능 비교 (목표 CSL 95%)\n")
print(as.data.frame(performance), row.names = FALSE, digits = 8)
cat("\n재고 기준의 최소·최대는 평가 365일 범위입니다. 정규성과 성과의 차이는 인과관계가 아닙니다.\n")
