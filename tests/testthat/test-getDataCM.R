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
# Projects of user 'me': 'empty' never started registration, 'open' has
# registration open with no participants, 'started' has participants.
# readDataOfProject always answers with the notice that the export is built.
cm_reply = function(txt, status = 200L) list(status = status, txt = txt)

stub_climmob = function(url, query) {
  if (grepl("readProjects", url)) {
    p = data.frame(project_cod = c("empty", "open", "started"),
                   project_regstatus = c(0L, 1L, 1L))
    p$owner = data.frame(user_name = c("me", "me", "me"))
    return(cm_reply(as.character(jsonlite::toJSON(p))))
  }
  if (grepl("readRegistryData", url)) {
    project = jsonlite::fromJSON(query$Body)$project_cod
    if (project == "empty") {
      return(cm_reply("Registration has not started.", 401L))
    }
    if (project == "open") {
      return(cm_reply('{"structure":{},"data":[]}'))
    }
    if (project == "started") {
      return(cm_reply('{"structure":{},"data":[{"id":1},{"id":2}]}'))
    }
    return(cm_reply("There is no project with that code.", 401L))
  }
  cm_reply("ClimMob is starting to generate the data of this project")
}

test_that("a project where registration never started returns empty", {
  local_mocked_bindings(.cm_get = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 3)
  expect_message(x <- getDataCM("key-empty", "empty", "me"),
                 "no associated data")
  expect_equal(x, list())
  expect_message(getProjectProgress("key-empty", "empty", "me"),
                 "no associated data")
  options(old)
})

test_that("a project with registration open and no participants returns empty", {
  local_mocked_bindings(.cm_get = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 3)
  expect_message(x <- getDataCM("key-open", "open", "me"),
                 "no associated data")
  expect_equal(x, list())
  options(old)
})

test_that("a project with participants keeps waiting for the export", {
  local_mocked_bindings(.cm_get = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 2)
  expect_error(suppressMessages(getDataCM("key-started", "started", "me")),
               "still preparing")
  options(old)
})

test_that("a project that cannot be checked keeps waiting", {
  local_mocked_bindings(.cm_get = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 2)
  expect_error(suppressMessages(getDataCM("key-other", "other", "you")),
               "still preparing")
  options(old)
})

test_that("the project list is requested once per key in a loop", {
  n = 0
  local_mocked_bindings(.cm_get = function(url, query) {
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
  local_mocked_bindings(.cm_get = function(url, query) {
    n <<- n + 1
    if (n == 1) cm_reply("ClimMob is starting to generate the data")
    else cm_reply('{"a":1}')
  })
  x = suppressMessages(ClimMobTools:::.get_cm_json("u", list(),
                                                   tries = 3, wait = 0))
  expect_equal(x, '{"a":1}')
})

test_that("a refused request still stops with a clear error", {
  local_mocked_bindings(.cm_get = function(url, query) {
    list(status = 403L, txt = "Forbidden")
  })
  expect_error(ClimMobTools:::.get_cm_json("u", list(), tries = 1, wait = 0),
               "refused")
})

test_that("a timeout returns a try-error when the option asks for it", {
  local_mocked_bindings(.cm_get = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 2,
                ClimMobTools.on_timeout = "try-error")
  expect_message(x <- getDataCM("key-tryerr", "started", "me"),
                 "Returning a try-error")
  expect_s3_class(x, "try-error")
  expect_s3_class(attr(x, "condition"), "error")
  expect_match(conditionMessage(attr(x, "condition")), "still preparing")
  expect_s3_class(suppressMessages(
    getProjectProgress("key-tryerr", "started", "me")), "try-error")
  options(old)
})

test_that("projects without data still return an empty list with the option", {
  local_mocked_bindings(.cm_get = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 2,
                ClimMobTools.on_timeout = "try-error")
  x = suppressMessages(getDataCM("key-tryerr-empty", "open", "me"))
  expect_equal(x, list())
  options(old)
})

test_that("a loop keeps going past a timeout", {
  local_mocked_bindings(.cm_get = stub_climmob)
  old = options(ClimMobTools.wait = 0, ClimMobTools.tries = 2,
                ClimMobTools.on_timeout = "try-error")
  codes = c("empty", "started", "open")
  out = lapply(codes, function(p) {
    suppressMessages(getDataCM("key-tryerr-loop", p, "me"))
  })
  expect_length(out, 3)
  expect_equal(codes[sapply(out, inherits, "try-error")], "started")
  options(old)
})

test_that("an unknown on_timeout value gives a clear error", {
  old = options(ClimMobTools.on_timeout = "skip")
  expect_error(ClimMobTools:::.get_cm_json("u", list(), tries = 1, wait = 0),
               "must be")
  options(old)
})
