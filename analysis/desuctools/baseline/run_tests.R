args <- commandArgs(TRUE)
pkg <- args[1]
out <- args[2]
live <- "alch_create_df|alch_get_survey_responses|sg_get$|sg_get_data"
rep <- testthat::MultiReporter$new(list(
  testthat::JunitReporter$new(file = out),
  testthat::ListReporter$new()
))
res <- testthat::test_local(
  pkg,
  filter = live,
  invert = TRUE,
  reporter = rep,
  stop_on_failure = FALSE,
  load_package = "source"
)
df <- as.data.frame(res)
cat(sprintf(
  "files=%d tests=%d expectations=%d failed=%d error=%d skipped=%d warnings=%d\n",
  length(unique(df$file)),
  nrow(df),
  sum(df$nb),
  sum(df$failed),
  sum(df$error),
  sum(df$skipped),
  sum(df$warning)
))
