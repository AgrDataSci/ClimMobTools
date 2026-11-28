test_that("data from the example project match the stored copy", {
  skip_without_key()
  load(test_path("..", "test_data.rda"))
  cm = getDataCM(climmob_key(), "chocolates",
                 pivot.wider = TRUE, tidynames = TRUE)
  expect_true(all(cm == chocolates, na.rm = TRUE))
})

test_that("an invalid key gives a clear error", {
  skip_on_cran()
  skip_if_offline("climmob.net")
  expect_error(getDataCM("1234", "x", "y"))
})

test_that("request bodies are valid JSON even with quotes in names", {
  b = ClimMobTools:::.request_body('my "project"', "user")
  parsed = jsonlite::fromJSON(b)
  expect_equal(parsed$project_cod, 'my "project"')
  expect_equal(parsed$user_owner, "user")
})

test_that("the export notice is recognised and JSON is not", {
  expect_true(ClimMobTools:::.is_generating(
    "ClimMob is starting to generate the data of this project"))
  expect_false(ClimMobTools:::.is_generating("This Apikey does not exist"))
  expect_false(isTRUE(jsonlite::validate("ClimMob is starting to generate")))
})

# Offline tests: the API is replaced by a stub that mimics ClimMob.
# Two projects of user 'me': 'empty' never started registration,
# 'started' did. Both answer with the notice that the export is built.
stub_climmob = function(url, query) {
  if (grepl("readProjects", url)) {
    p = data.frame(project_cod = c("empty", "started"),
                   project_regstatus = c(0L, 1L))
    p$owner = data.frame(user_name = c("me", "me"))
    return(as.character(jsonlite::toJSON(p)))
  }
  "ClimMob is starting to generate the data of this project"
}

test_that("a project without registration returns at once and empty", {
  local_mocked_bindings(.cm_request = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 3)
  expect_message(x <- getDataCM("key-empty", "empty", "me"),
                 "no associated data")
  expect_equal(x, list())
  expect_message(getProjectProgress("key-empty", "empty", "me"),
                 "no associated data")
  options(old)
})

test_that("a project with registration keeps waiting for the export", {
  local_mocked_bindings(.cm_request = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 2)
  expect_error(suppressMessages(getDataCM("key-started", "started", "me")),
               "still preparing")
  options(old)
})

test_that("a project missing from the project list keeps waiting", {
  local_mocked_bindings(.cm_request = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 2)
  expect_error(suppressMessages(getDataCM("key-other", "other", "you")),
               "still preparing")
  options(old)
})

test_that("the project list is requested once per key in a loop", {
  n = 0
  local_mocked_bindings(.cm_request = function(url, query) {
    if (grepl("readProjects", url)) n <<- n + 1
    stub_climmob(url, query)
  })
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 3)
  for (i in 1:3) suppressMessages(getDataCM("key-loop", "empty", "me"))
  expect_equal(n, 1)
  options(old)
})

test_that("JSON that arrives after the notice is returned", {
  n = 0
  local_mocked_bindings(.cm_request = function(url, query) {
    n <<- n + 1
    if (n == 1) "ClimMob is starting to generate the data" else '{"a":1}'
  })
  x = suppressMessages(ClimMobTools:::.get_cm_json("u", list(),
                                                   tries = 3, wait = 0))
  expect_equal(x, '{"a":1}')
})
