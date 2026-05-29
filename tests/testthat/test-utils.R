test_that("expression type detection works", {
  expect_true(shinyStep:::is_for_loop(quote(for (i in 1:3) i)))
  expect_true(shinyStep:::is_while_loop(quote(while (FALSE) 1)))
  expect_true(shinyStep:::is_repeat_loop(quote(repeat break)))
  expect_true(shinyStep:::is_if_expr(quote(if (TRUE) 1)))

  expect_true(shinyStep:::is_compound(quote(for (i in 1:3) i)))
  expect_true(shinyStep:::is_compound(quote(if (TRUE) 1 else 2)))
  expect_false(shinyStep:::is_compound(quote(x + 1)))
  expect_false(shinyStep:::is_compound(quote(f(1, 2))))

  expect_true(shinyStep:::is_break_expr(quote(break)))
  expect_true(shinyStep:::is_next_expr(quote(next)))
  expect_true(shinyStep:::is_return_expr(quote(return(1))))
  expect_false(shinyStep:::is_break_expr(quote(x)))
})

test_that("split_body_expressions splits braced and bare bodies", {
  f1 <- function() { a <- 1; b <- 2; a + b }
  parts <- shinyStep:::split_body_expressions(f1)
  expect_length(parts, 3L)

  f2 <- function() 42
  parts2 <- shinyStep:::split_body_expressions(f2)
  expect_length(parts2, 1L)
  expect_equal(parts2[[1L]], 42)
})

test_that("split_body_from_expr handles braced and single expressions", {
  e1 <- quote({ a; b; c })
  expect_length(shinyStep:::split_body_from_expr(e1), 3L)

  e2 <- quote(a + 1)
  expect_length(shinyStep:::split_body_from_expr(e2), 1L)
})

test_that("parse_top_level returns expressions or annotated stop on error", {
  res <- shinyStep:::parse_top_level("a <- 1\nb <- 2")
  expect_length(res, 2L)

  empty <- shinyStep:::parse_top_level("   ")
  expect_length(empty, 0L)

  bad <- shinyStep:::parse_top_level("a <- ")
  expect_true(isTRUE(attr(bad, "parse_error")))
})

test_that("is_valid_r_name accepts valid names and rejects reserved words", {
  expect_true(shinyStep:::is_valid_r_name("foo"))
  expect_true(shinyStep:::is_valid_r_name("x.y_2"))
  expect_false(shinyStep:::is_valid_r_name("1foo"))
  expect_false(shinyStep:::is_valid_r_name(""))
  expect_false(shinyStep:::is_valid_r_name("for"))
  expect_false(shinyStep:::is_valid_r_name("if"))
  expect_false(shinyStep:::is_valid_r_name("TRUE"))
})

test_that("eval_with_capture captures value and errors", {
  e <- new.env(parent = baseenv())
  ok <- shinyStep:::eval_with_capture(quote(1 + 1), e)
  expect_equal(ok$value, 2)
  expect_null(ok$error)

  bad <- shinyStep:::eval_with_capture(quote(stop("boom")), e)
  expect_s3_class(bad$error, "error")
  expect_match(conditionMessage(bad$error), "boom")
})

test_that("append_log prefixes by type and accumulates", {
  log <- shiny::reactiveVal("")
  shiny::isolate({
    shinyStep:::append_log(log, "first", type = "info")
    shinyStep:::append_log(log, "second", type = "error")
    txt <- log()
    expect_match(txt, "^\\[Info\\] first")
    expect_match(txt, "\\[Error\\] second$")
  })
})

test_that(".strip_fn_wrapper strips a single wrapped function definition", {
  body <- "f <- function(x) {\n  x + 1\n}"
  expect_equal(trimws(shinyStep:::.strip_fn_wrapper(body)), "x + 1")

  bare <- "function(x) { x * 2 }"
  expect_match(shinyStep:::.strip_fn_wrapper(bare), "x \\* 2")

  multi <- "g <- function(x) x\ng(1)"
  expect_equal(shinyStep:::.strip_fn_wrapper(multi), multi)

  plain <- "y + 1"
  expect_equal(shinyStep:::.strip_fn_wrapper(plain), plain)
})

test_that(".format_signature builds a comma-separated signature", {
  args <- list(
    list(name = "x", default = ""),
    list(name = "y", default = "2"),
    list(name = "",  default = "ignored")
  )
  expect_equal(shinyStep:::.format_signature(args), "x, y = 2")
  expect_equal(shinyStep:::.format_signature(list()), "")
})

test_that(".assemble_fn_code joins name, signature, and body", {
  code <- shinyStep:::.assemble_fn_code(
    "f",
    "x + 1",
    list(list(name = "x", default = ""))
  )
  expect_match(code, "^f <- function\\(x\\)")
  expect_match(code, "x \\+ 1")
})

test_that(".format_call_from_testvals skips args without a test_value", {
  args <- list(
    list(name = "x", default = "", test_value = "1"),
    list(name = "y", default = "", test_value = ""),
    list(name = "z", default = "", test_value = "list(1, 2)")
  )
  expect_equal(
    shinyStep:::.format_call_from_testvals(args),
    "x = 1, z = list(1, 2)"
  )
})

test_that("parse_body_lines returns line numbers for top-level body statements", {
  code <- "f <- function(x) {\n  a <- 1\n  b <- 2\n  a + b\n}"
  lines <- shinyStep:::parse_body_lines(code)
  expect_equal(lines, c(2L, 3L, 4L))

  bad <- shinyStep:::parse_body_lines("not valid <- <-")
  expect_null(bad)
})
