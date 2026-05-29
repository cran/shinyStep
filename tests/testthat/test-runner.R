test_that("make_runner returns a runner with the expected structure", {
  shiny::isolate({
    r <- make_runner()
    expect_type(r, "list")
    expect_named(r, c("state", "registry", "pd"), ignore.order = TRUE)
    expect_s3_class(r$state, "reactivevalues")
    expect_true(is.environment(r$registry))
    expect_true(is.environment(r$pd))
  })
})

test_that("stop_runner resets running and paused state", {
  shiny::isolate({
    r <- make_runner()
    log <- shiny::reactiveVal("")
    r$state$running <- TRUE
    r$state$paused  <- TRUE
    r$state$step_stack <- list(list(type = "fn"))
    stop_runner(r, log)
    expect_false(isTRUE(r$state$running))
    expect_false(isTRUE(r$state$paused))
    expect_true(isTRUE(r$state$ended))
    expect_length(r$state$step_stack, 0L)
  })
})
