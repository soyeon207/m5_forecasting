# Regenerate demonstration charts and tables from saved analysis results.
demo_result <- local({
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) > 1L || (length(args) == 1L && !args[1] %in% c("demo", "all")))
    stop("Usage: Rscript --vanilla visualization/run_all.R [demo|all]")
  source("visualization/pipeline.R", local = TRUE, encoding = "UTF-8")
  generate_demo()
})
