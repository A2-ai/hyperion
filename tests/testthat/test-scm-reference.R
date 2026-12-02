test_that("SCM references read current values and save replacement assignments", {
  p <- local_scm_project(effects = c("WT_CL", "WT_V"))
  scm <- p$scm
  other <- read_scm(p$config)
  alias <- scm
  scm$forward_alpha <- 0.01
  expect_equal(other$forward_alpha, 0.01)
  expect_equal(alias[["forward_alpha"]], 0.01)
  expect_equal(check_scm(other)$options$forward_alpha, 0.01)
  expect_null(attr(scm, "edited"))

  other[["num_rounds"]] <- 2
  expect_equal(scm$num_rounds, 2L)
  other[c("max_retries", "cov_step")] <- list(5, TRUE)
  expect_equal(scm[c("max_retries", "cov_step")], list(max_retries = 5L, cov_step = TRUE))
  scm$covariates$effects[[1]]@initial <- 0.5
  expect_equal(other$covariates$effects[[1]]@initial, 0.5)
  scm[[c("covariates", "effects")]][[2]] <- ScmEffect("WT_V", initial = 0.8)
  expect_equal(other$covariates$effects[[2]]@initial, 0.8)
  scm$covariates$continuous$initial <- 0.25
  expect_equal(other$covariates$continuous$initial, 0.25)

  # Extracted values and explicit snapshots are ordinary detached R values.
  snapshot <- as.list(scm)
  snapshot$forward_alpha <- 0.02
  expect_equal(scm$forward_alpha, 0.01)
  expect_equal(length(scm), length(as.list(scm)))
  expect_equal(names(scm), names(as.list(scm)))
  expect_match(paste(capture.output(str(scm)), collapse = "\n"), "forward_alpha")
  scm$forward_alpha <- NULL
  expect_null(other$forward_alpha)
  expect_false("forward_alpha" %in% names(other))
  expect_equal(check_scm(other)$options$forward_alpha, 0.05)
})

test_that("SCM editing helpers write through objects without reassignment", {
  p <- local_scm_project(effects = "WT_CL")
  scm <- p$scm
  other <- read_scm(p$config)
  returned <- suppressMessages(scm |>
    add_scm_effect("WT_V") |>
    update_scm_effect("WT_V", initial = 0.5) |>
    update_scm_settings(direction = "forward", forward_alpha = 0.01) |>
    remove_scm_effect("WT_CL"))
  expect_s3_class(returned, "hyperion_nonmem_scm")
  expect_equal(scm$covariates$effects, list(ScmEffect("WT_V", initial = 0.5)))
  expect_equal(other$direction, "forward")
  expect_equal(check_scm(scm)$options$forward_alpha, 0.01)
  expect_true('direction = ["forward"]' %in% readLines(p$config))
  expect_match(build_scm_display_parts(other)$alphas, "forward = 0.01", fixed = TRUE)
  expect_match(as.character(knit_print.hyperion_nonmem_scm(other)), "forward = 0.01", fixed = TRUE)
  expect_message(print(other), "0.01")
  # Paths retain their existing return type and also update existing references.
  expect_equal(normalizePath(suppressMessages(update_scm_settings(p$config, num_rounds = 3))), normalizePath(p$config))
  expect_equal(scm$num_rounds, 3L)
})

test_that("invalid SCM edits and failed replacement leave the file unchanged", {
  p <- local_scm_project(effects = "WT_CL")
  scm <- p$scm
  before <- readLines(p$config)
  expect_error(scm$forward_alpha <- "oops", "single number")
  expect_error(scm$forward_alpha <- 1, "between 0 and 1")
  expect_error(scm$num_rounds <- Inf, "whole number")
  expect_error(scm$retry_jitter <- -0.1, "at least 0")
  expect_error(scm$model <- NULL, "single non-empty path")
  expect_error(scm$direction <- NULL, "cannot be removed")
  expect_error(scm$direction <- "sideways", "direction")
  expect_error(scm$covariates$effects <- c("WT_CL", "WT_CL"), "Duplicate effect")
  expect_error(scm$covariates$effects[[1]] <- list(name = "WT_CL", lower = 2, upper = 1), "below")
  expect_error(scm$covariates$continuous$initial <- "oops", "not <character>")
  expect_error(scm$covariates$categorical <- list(typo = 1), "optional initial")
  expect_error(scm$forward_alhpa <- 0.01, "SCM edits must name")
  expect_identical(readLines(p$config), before)
  local_mocked_bindings(file.rename = function(...) FALSE, .package = "base")
  expect_error(scm$forward_alpha <- 0.01, "Could not replace")
  expect_identical(readLines(p$config), before)
  expect_equal(scm$forward_alpha, 0.05)
  expect_length(list.files(dirname(p$config), pattern = "^\\.scm-", all.files = TRUE), 0)
})

test_that("SCM references retain their file across directory and project changes", {
  p <- local_scm_project(effects = "WT_CL")
  scm <- p$scm
  withr::local_dir(tempdir())
  withr::local_options(hyperion.config_dir = tempdir())
  scm$forward_alpha <- 0.01
  expect_equal(read_scm(p$config)$forward_alpha, 0.01)
  unlink(p$config)
  expect_error(scm$forward_alpha, "not found")
  expect_error(print(scm), "not found")
})
