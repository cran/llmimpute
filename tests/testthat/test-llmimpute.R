# ── Offline engine tests (no API key, no internet required) ───────────────────

test_that("lmi_impute_offline: auto mode fills all missing values", {
  df <- data.frame(
    age    = c(25L, NA, 35L, 40L, NA),
    income = c(50000, 60000, NA, 80000, 55000),
    edu    = c("BSc", NA, "MSc", "BSc", "PhD"),
    stringsAsFactors = FALSE
  )
  r <- lmi_impute_offline(df, verbose = FALSE)
  expect_s3_class(r, "lmi_result")
  expect_false(anyNA(r$data))
  expect_true(is.numeric(r$data$age))
  expect_true(is.numeric(r$data$income))
})

test_that("lmi_impute_offline: audit trail has required columns", {
  df <- data.frame(x = c(1, NA, 3))
  r  <- lmi_impute_offline(df, verbose = FALSE)
  expect_named(r$imputations,
    c("row", "col", "original", "imputed", "confidence", "reasoning"))
})

test_that("lmi_impute_offline: confidence scores in [0, 100]", {
  df <- data.frame(x = c(1, NA, 3, NA, 5))
  r  <- lmi_impute_offline(df, verbose = FALSE)
  expect_true(all(r$imputations$confidence >= 0 &
                    r$imputations$confidence <= 100))
})

test_that("lmi_impute_offline: no missing returns unchanged data", {
  df <- data.frame(x = 1:5)
  r  <- lmi_impute_offline(df, verbose = FALSE)
  expect_equal(nrow(r$imputations), 0L)
  expect_equal(r$data, df)
})

test_that("lmi_impute_offline: cols restricts imputation scope", {
  df <- data.frame(a = c(1, NA, 3), b = c(NA, 2, NA))
  r  <- lmi_impute_offline(df, cols = "a", verbose = FALSE)
  expect_false(is.na(r$data$a[2]))
  expect_true(is.na(r$data$b[1]))
})

test_that("lmi_impute_offline: na_strings converted to NA before imputation", {
  df <- data.frame(x = c("1", "N/A", "3"), stringsAsFactors = FALSE)
  r  <- lmi_impute_offline(df, na_strings = "N/A", method = "mode",
                            verbose = FALSE)
  expect_false(is.na(r$data$x[2]))
})

test_that("lmi_impute_offline: seed gives reproducible hot-deck results", {
  df <- data.frame(x = c(1, NA, 3, 4, NA))
  r1 <- lmi_impute_offline(df, method = "hotdeck", seed = 7L, verbose = FALSE)
  r2 <- lmi_impute_offline(df, method = "hotdeck", seed = 7L, verbose = FALSE)
  expect_identical(r1$imputations$imputed, r2$imputations$imputed)
})

test_that("lmi_impute_offline: median uses column median", {
  df <- data.frame(x = c(1, NA, 3, 100, 5))
  r  <- lmi_impute_offline(df, method = "median", verbose = FALSE)
  expect_equal(r$data$x[2], median(c(1, 3, 100, 5)))
})

test_that("lmi_impute_offline: mode picks most frequent category", {
  df <- data.frame(edu = c("BSc", NA, "BSc", "MSc", "BSc"),
                   stringsAsFactors = FALSE)
  r  <- lmi_impute_offline(df, method = "mode", verbose = FALSE)
  expect_equal(r$data$edu[2], "BSc")
})

test_that("lmi_impute_offline: LOCF carries last value forward", {
  df <- data.frame(x = c(10, NA, NA, 20))
  r  <- lmi_impute_offline(df, method = "locf", verbose = FALSE)
  expect_equal(r$data$x[2], 10)
  expect_equal(r$data$x[3], 10)
})

test_that("lmi_impute_offline: NOCB carries next value backward", {
  df <- data.frame(x = c(NA, NA, 30))
  r  <- lmi_impute_offline(df, method = "nocb", verbose = FALSE)
  expect_equal(r$data$x[1], 30)
})

test_that("lmi_impute_offline: PMM returns a value from the observed set", {
  df <- data.frame(x = c(10, 20, NA, 40, 50), y = c(1, 2, 3, 4, 5))
  r  <- lmi_impute_offline(df, method = "pmm", verbose = FALSE)
  expect_true(as.numeric(r$imputations$imputed[1]) %in% c(10, 20, 40, 50))
})

test_that("lmi_impute_offline: hotdeck returns a value from observed set", {
  df <- data.frame(x = c(1, 2, NA, 4))
  r  <- lmi_impute_offline(df, method = "hotdeck", seed = 42L, verbose = FALSE)
  expect_true(r$data$x[3] %in% c(1, 2, 4))
})

test_that("lmi_impute_offline: KNN preserves numeric column type", {
  df <- data.frame(x = c(1, 2, NA, 4, 5), y = c(10, 20, 30, 40, 50))
  r  <- lmi_impute_offline(df, method = "knn", knn_k = 2L, verbose = FALSE)
  expect_false(is.na(r$data$x[3]))
  expect_true(is.numeric(r$data$x))
})

test_that("lmi_impute_offline: all 19 algorithms complete without error", {
  df <- data.frame(
    age    = c(25, NA, 35, 40, NA, 30, 28, 45, 52, 38),
    income = c(50000, 60000, NA, 80000, 55000, 70000, 45000, NA, 90000, 65000),
    score  = c(72, 68, NA, 85, NA, 79, 66, 88, 91, 74),
    edu    = c("BSc", NA, "MSc", "BSc", "PhD", "MSc", "BSc", NA, "PhD", "BSc"),
    stringsAsFactors = FALSE
  )
  algos <- c("mean", "median", "mode", "locf", "nocb", "hotdeck", "pmm",
             "knn", "linear", "lasso", "ridge", "bayesian_ridge", "svr",
             "decision_tree", "random_forest", "gradient_boost",
             "missforest", "pca_impute", "softimpute")
  for (m in algos) {
    r <- suppressWarnings(
      lmi_impute_offline(df, method = m, verbose = FALSE, seed = 42L))
    expect_true(inherits(r, "lmi_result"), info = paste0("class for ", m))
    expect_false(anyNA(r$data$age), info = paste0("age NA-free for ", m))
    expect_false(anyNA(r$data$income), info = paste0("income NA-free for ", m))
    expect_true(is.numeric(r$data$age), info = paste0("age numeric for ", m))
  }
})

# ── lmi_impute() auto-fallback (no API key) ───────────────────────────────────

test_that("lmi_impute: falls back to offline when no API key present", {
  withr::with_options(list(llmimpute.api_key = NULL), {
    withr::with_envvar(list(ANTHROPIC_API_KEY = ""), {
      df  <- data.frame(x = c(1, NA, 3))
      res <- expect_no_error(lmi_impute(df, verbose = FALSE))
      expect_s3_class(res, "lmi_result")
      expect_false(is.na(res$data$x[2]))
      expect_match(res$summary$model, "offline")
    })
  })
})

test_that("lmi_impute: offline_fallback=FALSE raises error when no key", {
  withr::with_options(list(llmimpute.api_key = NULL), {
    withr::with_envvar(list(ANTHROPIC_API_KEY = ""), {
      df <- data.frame(x = c(1, NA, 3))
      expect_error(
        lmi_impute(df, offline_fallback = FALSE, verbose = FALSE),
        class = "rlang_error"
      )
    })
  })
})

test_that("lmi_impute: offline=TRUE bypasses key check entirely", {
  withr::with_options(list(llmimpute.api_key = NULL), {
    withr::with_envvar(list(ANTHROPIC_API_KEY = ""), {
      df  <- data.frame(x = c(1, NA, 3))
      res <- lmi_impute(df, offline = TRUE, verbose = FALSE)
      expect_s3_class(res, "lmi_result")
    })
  })
})

# ── API configuration ─────────────────────────────────────────────────────────

test_that("lmi_set_api_key: stores key in options", {
  withr::with_options(list(llmimpute.api_key = NULL), {
    withr::with_envvar(list(ANTHROPIC_API_KEY = ""), {
      lmi_set_api_key("test-key-123")
      expect_equal(getOption("llmimpute.api_key"), "test-key-123")
    })
  })
})

test_that("lmi_set_api_key: reads from environment variable", {
  withr::with_options(list(llmimpute.api_key = NULL), {
    withr::with_envvar(list(ANTHROPIC_API_KEY = "env-key-abc"), {
      lmi_set_api_key()
      expect_equal(getOption("llmimpute.api_key"), "env-key-abc")
    })
  })
})

test_that("lmi_set_api_key: errors when no key is available", {
  withr::with_options(list(llmimpute.api_key = NULL), {
    withr::with_envvar(list(ANTHROPIC_API_KEY = ""), {
      expect_error(lmi_set_api_key(), class = "rlang_error")
    })
  })
})

test_that("lmi_set_model / lmi_get_model: round-trip", {
  withr::with_options(list(llmimpute.model = NULL), {
    lmi_set_model("claude-haiku-4-5-20251001")
    expect_equal(lmi_get_model(), "claude-haiku-4-5-20251001")
  })
})

# ── Diagnostics ───────────────────────────────────────────────────────────────

test_that("lmi_diagnose: returns data.frame with expected columns", {
  df  <- data.frame(a = 1:3, b = c("x", "y", NA), stringsAsFactors = FALSE)
  out <- lmi_diagnose(df)
  expect_s3_class(out, "data.frame")
  expect_named(out, c("column", "type", "n_missing", "pct_missing", "n_unique"))
})

test_that("lmi_diagnose: reports correct missing counts", {
  df  <- data.frame(a = c(1, NA, 3), b = c("x", "y", NA),
                    stringsAsFactors = FALSE)
  out <- lmi_diagnose(df)
  expect_equal(out$n_missing[out$column == "a"], 1L)
  expect_equal(out$n_missing[out$column == "b"], 1L)
  expect_equal(out$pct_missing[out$column == "a"], 33.3)
})

test_that("lmi_diagnose: rejects non-data.frame input", {
  expect_error(lmi_diagnose(list(a = 1)), class = "rlang_error")
})

# ── S3 methods ────────────────────────────────────────────────────────────────

test_that("summary.lmi_result: returns per-column data.frame", {
  df  <- data.frame(x = c(1, NA, 3), y = c(NA, 2, NA))
  res <- lmi_impute_offline(df, verbose = FALSE)
  s   <- summary(res)
  expect_s3_class(s, "data.frame")
  expect_true("column" %in% names(s))
  expect_true("mean_confidence" %in% names(s))
})

test_that("as.data.frame.lmi_result: extracts imputed data.frame", {
  df  <- data.frame(x = c(1, NA, 3))
  res <- lmi_impute_offline(df, verbose = FALSE)
  out <- as.data.frame(res)
  expect_s3_class(out, "data.frame")
  expect_false(anyNA(out$x))
})

test_that("print.lmi_result: runs without error", {
  df  <- data.frame(x = c(1, NA, 3))
  res <- lmi_impute_offline(df, verbose = FALSE)
  expect_no_error(print(res))
})

# ── Utilities ─────────────────────────────────────────────────────────────────

test_that("lmi_methods: returns character vector with >= 19 elements", {
  out <- lmi_methods()
  expect_type(out, "character")
  expect_gte(length(out), 19L)
})

test_that("lmi_models: returns character vector", {
  out <- lmi_models()
  expect_type(out, "character")
  expect_gte(length(out), 3L)
})

test_that("lmi_export: errors on wrong input type", {
  expect_error(lmi_export(list()), class = "rlang_error")
})

test_that("lmi_export: writes CSV files and returns paths", {
  df  <- data.frame(x = c(1, NA, 3))
  res <- lmi_impute_offline(df, verbose = FALSE)
  td  <- tempdir()
  withr::with_dir(td, {
    paths <- lmi_export(res, path = td, prefix = "test_export",
                        overwrite = TRUE)
    expect_true(file.exists(paths["data"]))
    expect_true(file.exists(paths["audit"]))
  })
})
