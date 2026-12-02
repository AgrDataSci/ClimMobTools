test_that("an invalid key gives an error", {
  skip_on_cran()
  skip_if_offline("climmob.net")
  expect_error(getProjectsCM("1234"))
})

test_that("projects are listed with a valid key", {
  skip_without_key()
  p = getProjectsCM(climmob_key())
  expect_false(is.null(p))
})

test_that("projects carry their registration and assessment status", {
  local_mocked_bindings(.cm_get = function(url, query) {
    p = data.frame(project_id = c("a1", "b2"),
                   project_cod = c("empty", "started"),
                   project_name = c("Empty", "Started"),
                   project_pi = "PI", project_piemail = "pi@example.org",
                   project_tags = "", project_numobs = c(30L, 50L),
                   project_cnty = "TZ",
                   project_creationdate = "2026-01-01 00:00:00",
                   project_regstatus = c(0L, 2L),
                   project_assstatus = c(0L, 1L))
    p$owner = data.frame(user_name = c("me", "me"))
    list(status = 200L, txt = as.character(jsonlite::toJSON(p)))
  })
  p = getProjectsCM("key")
  expect_equal(p$registration_status, c(0L, 2L))
  expect_equal(p$assessment_status, c(0L, 1L))
})

test_that("a key without projects gives a message and returns NULL", {
  local_mocked_bindings(.cm_get = function(url, query) {
    list(status = 200L, txt = "[]")
  })
  expect_message(p <- getProjectsCM("key"), "No project")
  expect_null(p)
})

test_that("print returns a CM_df object invisibly", {
  x = data.frame(a = 1:3, b = c("x", "y", "z"))
  class(x) = union("CM_df", class(x))
  out = NULL
  utils::capture.output(out <- withVisible(print(x)))
  expect_false(out$visible)
  expect_identical(out$value, x)
})
