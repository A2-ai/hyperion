test_that("SCM replacement assignments mark snapshots as edited", {
  scm <- read_scm(scm_fixture("scm", "1001scm.toml"))
  expect_false(attr(scm, "edited"))
  original_source <- attr(scm, "config_source")

  edits <- list(
    function(x) { x$forward_alpha <- 0.01; x },
    function(x) { x[["forward_alpha"]] <- 0.01; x },
    function(x) { x["forward_alpha"] <- list(0.01); x },
    function(x) { x$covariates$effects <- list(); x },
    function(x) { x$covariates$effects[[1]]@initial <- 0.5; x },
    function(x) { x$forward_alpha <- NULL; x }
  )
  for (edit in edits) {
    changed <- edit(scm)
    expect_true(attr(changed, "edited"))
    expect_s3_class(changed, "hyperion_nonmem_scm")
    expect_identical(attr(changed, "config_source"), original_source)
  }
  expect_false(attr(scm, "edited"))
  expect_equal(scm$forward_alpha, 0.05)
})

test_that("checking an edited snapshot warns and uses the saved config", {
  path <- scm_fixture("scm", "1001scm.toml")
  scm <- read_scm(path)
  scm$forward_alpha <- 0.01
  scm$covariates$effects <- list()
  expect_warning(plan <- check_scm(scm), class = "hyperion_scm_edited")
  expect_equal(plan$options$forward_alpha, 0.05)
  expect_length(plan$candidates, 3)
  expect_true(attr(scm, "edited"))
  expect_no_warning(suppressWarnings(check_scm(scm)))
  expect_no_warning(check_scm(path))
  fresh <- read_scm(path)
  expect_false(attr(fresh, "edited"))
  expect_no_warning(check_scm(fresh))
})

test_that("SCM readers warn once before reading an edited object's files", {
  scm <- read_scm(scm_complete_fixture("scm", "1001scm.toml"))
  scm$forward_alpha <- 0.01
  readers <- list(
    function() summary(scm),
    function() get_scm_status(scm),
    function() get_scm_model(scm, "final"),
    function() get_scm_lineage(scm)
  )
  for (read in readers) {
    warnings <- character()
    withCallingHandlers(read(), hyperion_scm_edited = function(w) {
      warnings <<- c(warnings, conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    expect_length(warnings, 1)
    expect_match(warnings, "backing file")
  }
})

test_that("SCM submit and stop warn before invoking their implementations", {
  scm <- read_scm(scm_fixture("scm", "1001scm.toml"))
  scm$forward_alpha <- 0.01
  events <- character()
  local_mocked_bindings(
    check_pharos_cli_version = function(...) NULL,
    submit_scm_to_slurm_impl = function(...) {
      events <<- c(events, "submit")
      stop("mock submit")
    },
    stop_scm_impl = function(...) {
      events <<- c(events, "stop")
      stop("mock stop")
    }
  )
  warned <- function(expr) {
    withCallingHandlers(expr, hyperion_scm_edited = function(w) {
      events <<- c(events, "warning")
      invokeRestart("muffleWarning")
    })
  }
  expect_error(warned(submit_scm_to_slurm(scm)), "mock submit")
  expect_error(warned(stop_scm(scm)), "mock stop")
  expect_identical(events, c("warning", "submit", "warning", "stop"))
})
