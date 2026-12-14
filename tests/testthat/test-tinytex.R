test_that("check_tinytex_installation compiles a minimal LaTeX document", {
  skip_on_cran()
  skip_if_no_latex()
  expect_true(check_tinytex_installation())
})

test_that("check_tinytex_installation reports failures with a message", {
  local_mocked_bindings(pdflatex = function(...) stop("boom"), .package = "tinytex")
  expect_message(ok <- check_tinytex_installation(), "TinyTeX check failed: boom")
  expect_false(ok)
})
