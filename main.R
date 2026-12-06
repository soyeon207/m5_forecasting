# ============================================================================
# 0. 패키지 설치 및 로드
# ============================================================================
# FALSE로 바꾸면 기존 분석 결과만 생성한다.
generate_demo_outputs <- TRUE
if (dir.exists(".r-library")) .libPaths(c(normalizePath(".r-library"), .libPaths()))
required_packages <- c("tidyverse", "lubridate", "scales")
if (generate_demo_outputs) required_packages <- c(required_packages, "ragg", "jsonlite")
missing_packages <- required_packages[!required_packages %in% installed.packages()[, "Package"]]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}
library(tidyverse)
library(lubridate)
library(scales)

# ============================================================================
# 1. 공통 분석 설정
# ============================================================================
target_store <- "CA_1"
base_url <- "https://raw.githubusercontent.com/soyeon207/m5_forecasting/main"
operating_days <- 365L
lead_time <- 3L
review_period <- 1L
protection_period <- lead_time + review_period
order_cost <- 10
holding_rate <- 0.20
service_target <- 95
z_value <- 1.645
min_active_ratio <- 0.90
min_group_days <- 20L
min_mean_gap <- 0.10

# TRUE: 안전계수 1.960, 2.326 추가 비교 (탐색적 실험)
run_z_experiments <- TRUE

# 시연 차트는 현재 승인된 5개 실험의 비교를 대상으로 한다.
if (generate_demo_outputs) {
  if (!run_z_experiments) stop("시연 차트에는 z 실험이 필요합니다. 분석만 실행하려면 generate_demo_outputs <- FALSE로 설정하세요.")
  stopifnot(all(file.exists(file.path("visualization", c(
    "pipeline.R", "config.R", "01_prepare_data.R", "02_charts.R", "03_demo_results.R", "04_chart_notes.R"
  )))))
}

# ============================================================================
# 2. 공통 전처리 및 판매 특성 분석 (한 번만 실행)
# ============================================================================
source("scripts/01_preprocessing.R", encoding = "UTF-8")
source("scripts/02_sales_analysis.R", encoding = "UTF-8")
original_model_items <- model_items

# ============================================================================
# 3. 단계별 개선 실험
# ============================================================================
experiments <- tibble(
  experiment = c("original", "no_month", "ss_floor"),
  exclude_month = c(FALSE, TRUE, TRUE),
  floor_enabled = c(FALSE, FALSE, TRUE),
  z = rep(z_value, 3)
)
if (run_z_experiments) {
  experiments <- bind_rows(experiments, tibble(
    experiment = c("z_1960", "z_2326"),
    exclude_month = TRUE,
    floor_enabled = TRUE,
    z = c(1.960, 2.326)
  ))
}

# 기존 results/ 파일을 덮어쓰지 않도록 실행별 폴더 생성
output_root <- file.path("results", paste0("experiments_", format(Sys.time(), "%Y%m%d_%H%M%S")))
stopifnot(!dir.exists(output_root))
dir.create(output_root, recursive = TRUE)
all_performance <- list()
all_summary <- list()

for (i in seq_len(nrow(experiments))) {
  config <- experiments[i, ]
  experiment_name <- config$experiment[[1]]
  excluded_features <- if (config$exclude_month[[1]]) "month" else character(0)
  use_ss_floor <- config$floor_enabled[[1]]
  improved_z <- config$z[[1]]
  result_dir <- file.path(output_root, experiment_name)
  model_items <- original_model_items

  message("Running experiment: ", experiment_name)
  source("scripts/03_inventory_model.R", encoding = "UTF-8")
  source("scripts/04_simulation.R", encoding = "UTF-8")
  source("scripts/05_evaluation.R", encoding = "UTF-8")

  all_performance[[i]] <- performance_by_type %>%
    mutate(experiment = experiment_name, .before = 1)
  all_summary[[i]] <- simulation_summary %>%
    mutate(experiment = experiment_name, .before = 1)

  # 대용량 일별 결과는 이미 저장했으므로 메모리에서 제거
  rm(simulation_daily, inventory_policy, policy_split, outputs, recommended_policy)
  gc()
}

# ============================================================================
# 4. 실험별 성능 비교 결과 저장
# ============================================================================
experiment_performance <- bind_rows(all_performance)
experiment_summary <- bind_rows(all_summary)
# 동일한 기본 모형은 비교표에서 한 번만 표시
experiment_comparison <- experiment_performance %>%
  filter(model_type == "improved" | experiment == "original") %>%
  mutate(model_label = if_else(model_type == "baseline", "baseline", experiment))
write_csv(experiments, file.path(output_root, "experiment_settings.csv"))
write_csv(experiment_comparison, file.path(output_root, "experiment_comparison.csv"), na = "")
write_csv(experiment_summary, file.path(output_root, "experiment_item_summary.csv"), na = "")
message("All analysis completed: ", output_root)

# ============================================================================
# 5. 이번 분석 결과로 시연용 차트와 핵심 결과표 생성
# ============================================================================
if (generate_demo_outputs) {
  demo_runner <- new.env(parent = globalenv())
  source("visualization/pipeline.R", local = demo_runner, encoding = "UTF-8")
  demo_result <- demo_runner$generate_demo(
    results_dir = output_root,
    output_dir = file.path(output_root, "demo")
  )
  message("분석·시연 자료 생성 완료: ", demo_result$output)
}
