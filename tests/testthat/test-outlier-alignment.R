# Regression test: log-scale outlier rows must stay aligned with the data when
# the natural-scale pass has already flagged outliers (na_action = "complete").

create_outlier_alignment_data <- function() {
  set.seed(42)
  n_experiments <- 4
  n_per_cell <- 40
  n_total <- n_experiments * 2 * n_per_cell

  data <- data.frame(
    experiment = rep(seq_len(n_experiments), each = 2 * n_per_cell),
    treatment = rep(rep(c("control", "treated"), each = n_per_cell), n_experiments),
    stringsAsFactors = FALSE
  )
  data$intensity <- exp(rnorm(n_total, mean = 4, sd = 0.3))

  # High values early in the table: outliers on the natural scale.
  high_rows <- c(3, 11, 27, 45, 62)
  data$intensity[high_rows] <- data$intensity[high_rows] * 50
  # Very low values late in the table: outliers on the log scale only.
  low_rows <- c(210, 233, 251, 270, 289, 305)
  data$intensity[low_rows] <- data$intensity[low_rows] * 1e-4

  list(data = data, high_rows = high_rows, low_rows = low_rows)
}

run_outlier_alignment <- function(data, na_action) {
  design <- new("RMeDesign",
    response_column = "intensity",
    condition_column = "treatment",
    condition_is_categorical = TRUE,
    experimental_columns = "experiment",
    crossed_columns = "experiment",
    na_action = na_action
  )
  model <- new("ProbabilityModel", error_is_non_normal = FALSE, family_p = NULL)
  suppressWarnings(suppressMessages(
    diagnoseDataModel(data = data, design = design, model = model)
  ))$Data_updated
}

test_that("log-scale outlier rows are aligned after natural-scale outlier removal", {
  test_case <- create_outlier_alignment_data()
  result <- run_outlier_alignment(test_case$data, "complete")

  # Both passes must have flagged something, otherwise the test checks nothing.
  expect_true("intensity_noOutlier" %in% colnames(result))
  expect_true("intensity_logTransformed_noOutlier" %in% colnames(result))
  natural_flagged <- which(is.na(result$intensity_noOutlier))
  log_flagged <- which(is.na(result$intensity_logTransformed_noOutlier))
  expect_true(length(natural_flagged) > 0)
  expect_true(length(log_flagged) > 0)

  # The planted low values are the log-scale outliers and must all be removed.
  expect_true(all(test_case$low_rows %in% log_flagged))

  # Every removed row must be one of the planted extreme values.
  expect_true(all(log_flagged %in% c(test_case$high_rows, test_case$low_rows)))
})

test_that("log-scale outlier rows do not depend on na_action when no data are missing", {
  test_case <- create_outlier_alignment_data()
  result_complete <- run_outlier_alignment(test_case$data, "complete")
  result_unique <- run_outlier_alignment(test_case$data, "unique")

  expect_identical(
    is.na(result_complete$intensity_logTransformed_noOutlier),
    is.na(result_unique$intensity_logTransformed_noOutlier)
  )
})

test_that("outlier rows are aligned when the covariate has missing values (na_action = 'unique')", {
  test_case <- create_outlier_alignment_data()
  data <- test_case$data
  data$row_id <- seq_len(nrow(data))
  set.seed(1)
  data$age <- runif(nrow(data), min = 20, max = 60)
  data$age[c(5, 100, 200)] <- NA

  run_with_covariate <- function(na_action) {
    design <- new("RMeDesign",
      response_column = "intensity",
      condition_column = "treatment",
      condition_is_categorical = TRUE,
      experimental_columns = "experiment",
      crossed_columns = "experiment",
      covariate = "age",
      covariate_is_categorical = FALSE,
      include_interaction = FALSE,
      na_action = na_action
    )
    model <- new("ProbabilityModel", error_is_non_normal = FALSE, family_p = NULL)
    suppressWarnings(suppressMessages(
      diagnoseDataModel(data = data, design = design, model = model)
    ))$Data_updated
  }

  result <- run_with_covariate("unique")

  # Rows with a missing covariate cannot be modelled and are dropped up front.
  expect_false(anyNA(result$age))
  expect_equal(nrow(result), nrow(data) - 3)

  natural_flagged <- result$row_id[is.na(result$intensity_noOutlier)]
  log_flagged <- result$row_id[is.na(result$intensity_logTransformed_noOutlier)]
  expect_true(length(natural_flagged) > 0)
  expect_true(all(natural_flagged %in% test_case$high_rows))
  expect_true(all(test_case$low_rows %in% log_flagged))
  expect_true(all(log_flagged %in% c(test_case$high_rows, test_case$low_rows)))

  # Only the covariate has missing values, so "complete" drops the same rows.
  result_complete <- run_with_covariate("complete")
  expect_identical(
    is.na(result$intensity_logTransformed_noOutlier),
    is.na(result_complete$intensity_logTransformed_noOutlier)
  )
})
