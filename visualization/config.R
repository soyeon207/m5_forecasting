# Shared settings for presentation artifacts. Existing analysis scripts are untouched.
if (dir.exists(".r-library")) .libPaths(c(normalizePath(".r-library"), .libPaths()))
required <- c("ggplot2", "dplyr", "tidyr", "purrr", "readr", "tibble", "ragg", "jsonlite")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install missing packages in .r-library: ", paste(missing, collapse = ", "))
suppressPackageStartupMessages({
  library(ggplot2); library(dplyr); library(tidyr); library(purrr); library(readr)
})
if (!exists("SOURCE", inherits = FALSE)) SOURCE <- Sys.getenv("M5_RESULTS_DIR", "results/experiments_20261203_081223")
if (!exists("OUT", inherits = FALSE)) OUT <- Sys.getenv("M5_REPORT_DIR", "reports/presentation")
if (!exists("DEMO_MODE", inherits = FALSE)) DEMO_MODE <- FALSE
META_DIR <- if (DEMO_MODE) file.path(OUT, ".cache") else OUT
for (sub in c("figures", "tables", if (!DEMO_MODE) "chart_data", ".cache"))
  dir.create(file.path(OUT, sub), recursive = TRUE, showWarnings = FALSE)
TRAIN_START <- as.Date("2014-05-24"); TRAIN_END <- as.Date("2015-05-23")
TEST_START <- as.Date("2015-05-24"); TEST_END <- as.Date("2016-05-22")
TARGET <- 95
FONT <- Sys.getenv("M5_FONT", "Apple SD Gothic Neo")
BLUE <- "#2864A7"; GRAY <- "#7B8491"; ORANGE <- "#C56A2D"; INK <- "#182A3B"
MODEL_LABELS <- c("기본", "실험 1", "실험 2", "실험 3", "실험 4-1", "실험 4-2")
EXPERIMENTS <- tibble::tribble(
  ~experiment, ~model_type, ~model_key, ~model_label, ~setting,
  "original", "baseline", "baseline", "기본", "고정형 · z=1.645",
  "original", "improved", "original", "실험 1", "특성 반영 · 월 포함",
  "no_month", "improved", "no_month", "실험 2", "월 제외",
  "ss_floor", "improved", "ss_floor", "실험 3", "월 제외 + 기본 안전재고 하한",
  "z_1960", "improved", "z_1960", "실험 4-1", "실험 3 조건 + z=1.960",
  "z_2326", "improved", "z_2326", "실험 4-2", "실험 3 조건 + z=2.326"
)
source_paths <- character(); checks <- tibble::tibble(check = character(), passed = logical(), detail = character())
read_source <- function(path, ...) {
  stopifnot(file.exists(path))
  source_paths <<- unique(c(source_paths, path))
  read_csv(path, show_col_types = FALSE, progress = FALSE, ...)
}
read_result <- function(exp, name, ...) read_source(file.path(SOURCE, exp, paste0(name, ".csv")), ...)
save_table <- function(x, name, chart = FALSE) {
  if (DEMO_MODE) return(invisible(NULL))
  write_excel_csv(x, file.path(OUT, if (chart) "chart_data" else "tables", paste0(name, ".csv")), na = "")
}
verify <- function(label, condition, detail = "") {
  ok <- isTRUE(condition)
  checks <<- bind_rows(checks, tibble::tibble(check = label, passed = ok, detail = detail))
  write_csv(checks, file.path(META_DIR, "validation_checks.csv"))
  if (!ok) stop("Validation failed: ", label, "; ", detail)
}
near_all <- function(x, y, tol = 1e-8) all(abs(x - y) <= tol | (is.na(x) & is.na(y)), na.rm = FALSE)
pct <- function(a, b) ifelse(b > 0, 100 * a / b, NA_real_)
num <- function(x, digits = 0) formatC(x, digits = digits, format = "f", big.mark = ",")
model_factor <- function(x) factor(x, levels = rev(MODEL_LABELS))
base_theme <- function(size = 12) theme_minimal(base_size = size, base_family = FONT) + theme(
  text = element_text(colour = INK), panel.grid.minor = element_blank(),
  panel.grid.major.y = element_blank(), plot.title = element_text(face = "bold", size = size + 1),
  axis.title = element_text(size = size), legend.position = "bottom", legend.title = element_blank(),
  strip.text = element_text(face = "bold"), plot.margin = margin(8, 16, 8, 8)
)
figure_index <- list()
figure_drawers <- list()
save_figure <- function(id, title, subtitle, plots, data, sources, footnote,
                        layout = "single", width = 13.33, height = 7.5) {
  save_table(data, id, chart = TRUE)
  draw <- function() {
    grid::grid.newpage()
    grid::grid.text(title, x = .035, y = .955, just = c("left", "center"),
                    gp = grid::gpar(fontfamily = FONT, fontsize = 21, fontface = "bold", col = INK))
    grid::grid.text(subtitle, x = .035, y = .905, just = c("left", "center"),
                    gp = grid::gpar(fontfamily = FONT, fontsize = 11, col = GRAY))
    region <- function(p, x, y, w, h) print(p, newpage = FALSE,
      vp = grid::viewport(x = x, y = y, width = w, height = h))
    if (layout == "single") region(plots[[1]], .5, .49, .95, .76)
    if (layout == "two") {
      region(plots[[1]], .265, .49, .47, .75); region(plots[[2]], .745, .49, .47, .75)
    }
    if (layout == "three") {
      region(plots[[1]], .5, .68, .94, .36)
      region(plots[[2]], .265, .30, .47, .37); region(plots[[3]], .745, .30, .47, .37)
    }
    grid::grid.text(footnote, x = .035, y = .045, just = c("left", "center"),
                    gp = grid::gpar(fontfamily = FONT, fontsize = 9, col = GRAY))
  }
  ragg::agg_png(file.path(OUT, "figures", paste0(id, ".png")), width = width, height = height, units = "in", res = 300)
  draw(); grDevices::dev.off()
  if (!DEMO_MODE) {
    grDevices::svg(file.path(OUT, "figures", paste0(id, ".svg")), width = width, height = height, family = FONT)
    draw(); grDevices::dev.off()
  }
  figure_drawers[[id]] <<- draw
  if (DEMO_MODE && interactive()) draw()
  figure_index[[id]] <<- list(id = id, title = title, subtitle = subtitle, sources = sources, footnote = footnote)
  message("Saved figure: ", id)
}
