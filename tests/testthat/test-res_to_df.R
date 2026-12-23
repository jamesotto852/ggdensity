test_that("res_to_df returns correct structure for each value of output", {

  data <- readRDS(test_path("fixtures", "df_norm.rds"))
  probs <- c(.99, .95, .80, .50)

  res <- get_hdr(data, method_kde(), probs)

  # Checking output == "bands"
  df_bands <- res_to_df(res, probs, group = 1, output = "bands")
  expect_type(df_bands, "list")
  expect_equal(colnames(df_bands), c("x", "y", "piece", "group", "subgroup", ".size", "probs"))
  expect(is.ordered(df_bands$probs), "probs is an ordered object")
  expect_equal(levels(df_bands$probs), scales::percent_format(accuracy = 1)(probs))

  # Checking output == "lines"
  df_lines <- res_to_df(res, probs, group = 1, output = "lines")
  expect_type(df_lines, "list")
  expect_equal(colnames(df_lines), c("x", "y", "piece", "group", ".size", "probs"))
  expect(is.ordered(df_lines$probs), "probs is an ordered object")
  expect_equal(levels(df_lines$probs), scales::percent_format(accuracy = 1)(probs))

  # Checking output == "points"
  df_points <- res_to_df(res, probs, group = 1, output = "points")
  expect_type(df_points, "list")
  expect_equal(colnames(df_points), c("x", "y", "probs"))
  expect(is.ordered(df_points$probs), "probs is an ordered object")
  expect_equal(levels(df_points$probs), scales::percent_format(accuracy = 1)(c(1, probs)))

})

test_that("res_to_df and 2d geoms handle close probs and equal HDRs", {

  data <- readRDS(test_path("fixtures", "df_norm.rds"))
  probs <- c(.99, .991)

  res_hist <- get_hdr(data, method_histogram(), probs)

  df_bands <- res_to_df(res_hist, probs, group = 1, output = "bands")
  expect_true(is.ordered(df_bands$probs))
  expect_equal(anyDuplicated(levels(df_bands$probs)), 0)
  expect_false(anyNA(df_bands$probs))

  df_lines <- res_to_df(res_hist, probs, group = 1, output = "lines")
  expect_true(is.ordered(df_lines$probs))
  expect_equal(anyDuplicated(levels(df_lines$probs)), 0)
  expect_false(anyNA(df_lines$probs))

  df_points <- res_to_df(res_hist, probs, group = 1, output = "points")
  expect_true(is.ordered(df_points$probs))
  expect_equal(anyDuplicated(levels(df_points$probs)), 0)
  expect_false(anyNA(df_points$probs))

  p_hdr <- ggplot(data, aes(x, y)) + geom_hdr(method = "histogram", probs = probs)
  expect_no_warning(built_hdr <- ggplot_build(p_hdr))
  expect_gt(nrow(built_hdr$data[[1]]), 0)

  p_lines <- ggplot(data, aes(x, y)) + geom_hdr_lines(method = "histogram", probs = probs)
  expect_no_warning(built_lines <- ggplot_build(p_lines))
  expect_gt(nrow(built_lines$data[[1]]), 0)

  p_points <- ggplot(data, aes(x, y)) + geom_hdr_points(method = "histogram", probs = probs)
  expect_no_warning(built_points <- ggplot_build(p_points))
  expect_equal(nrow(built_points$data[[1]]), nrow(data))

  p_dup <- ggplot(data, aes(x, y)) + geom_hdr(method = "histogram", probs = c(.99, .99))
  expect_no_warning(built_dup <- ggplot_build(p_dup))
  expect_equal(levels(built_dup$data[[1]]$probs), "99%")

})
