test_that("res_to_df_1d returns correct structure for each value of output", {

  data <- readRDS(test_path("fixtures", "df_norm.rds"))
  probs <- c(.99, .95, .80, .50)

  res <- get_hdr_1d(data$x, method_kde_1d(), probs)

  # Checking output == "rug"
  df_rug <- res_to_df_1d(res, probs, group = 1, output = "rug")
  expect_type(df_rug, "list")
  expect_equal(colnames(df_rug), c("x", "fhat", "fhat_discretized", "probs"))
  expect(is.ordered(df_rug$probs), "probs is an ordered object")
  expect_equal(levels(df_rug$probs), scales::percent_format(accuracy = 1)(probs))

})

test_that("res_to_df_1d and geom_hdr_rug handle close probs and equal HDRs", {

  data <- readRDS(test_path("fixtures", "df_norm.rds"))
  probs <- c(.99, .991)

  res <- get_hdr_1d(data$x, method_histogram_1d(), probs)
  df_rug <- res_to_df_1d(res, probs, group = 1, output = "rug")

  expect_true(is.ordered(df_rug$probs))
  expect_equal(anyDuplicated(levels(df_rug$probs)), 0)
  expect_false(anyNA(df_rug$probs))

  p <- ggplot(data, aes(x, y)) +
    geom_hdr_rug(method = "histogram", probs = probs)
  expect_no_warning(built <- ggplot_build(p))
  expect_gt(nrow(built$data[[1]]), 0)

})
