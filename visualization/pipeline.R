# Shared entry point for main.R and standalone demonstration runs.
generate_demo <- function(
    results_dir = Sys.getenv("M5_RESULTS_DIR", "results/experiments_20261203_081223"),
    output_dir = Sys.getenv("M5_REPORT_DIR", "reports/demo")) {
  # Keep visualization helpers separate from the analysis session.
  context <- new.env(parent = globalenv())
  context$SOURCE <- results_dir
  context$OUT <- output_dir
  context$DEMO_MODE <- TRUE
  run <- function(file) source(file, local = context, encoding = "UTF-8")
  run("visualization/config.R")
  run("visualization/01_prepare_data.R")
  run("visualization/02_charts.R")
  run("visualization/03_demo_results.R")
  message("시연 자료 생성 완료: ", output_dir, " (차트 11개 · 핵심 결과표 4개)")
  invisible(list(source = results_dir, output = output_dir,
    figures = names(context$figure_drawers), tables = context$demo_tables,
    show_chart = function(id = "C06_experiment_service") {
      if (!id %in% names(context$figure_drawers)) stop("알 수 없는 차트 ID: ", id)
      context$figure_drawers[[id]]()
      invisible(id)
    }))
}
