test_that("SCM submission returns its details invisibly and still reports them", {
  result <- list(
    job_id = 12345,
    job_name = "scm_1001",
    log = "scm/1001/driver.log",
    config = "scm/1001scm.toml",
    warnings = character(),
    discard_note = NULL
  )
  local_mocked_bindings(
    check_pharos_cli_version = function(...) NULL,
    submit_scm_to_slurm_impl = function(...) result
  )
  messages <- character()
  returned <- withCallingHandlers(
    withVisible(submit_scm_to_slurm(result$config)),
    message = function(m) {
      messages <<- c(messages, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_false(returned$visible)
  expect_identical(returned$value, result)
  expect_match(paste(messages, collapse = "\n"), "12345")
  expect_match(paste(messages, collapse = "\n"), result$log, fixed = TRUE)

  result$warnings <- "Test submission warning"
  result$discard_note <- "Discarded previous process"
  expect_warning(
    returned <- suppressMessages(withVisible(submit_scm_to_slurm(result$config))),
    "Test submission warning"
  )
  expect_false(returned$visible)
  expect_identical(returned$value, result)
})
