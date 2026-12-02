# Offline tests: the API is replaced by a stub that mimics ClimMob

test_that("the request goes to the chosen server with the project in the body", {
  seen = NULL
  local_mocked_bindings(.cm_get = function(url, query) {
    seen <<- list(url = url, query = query)
    list(status = 200L,
         txt = '[{"question_name":"overallperf","question_desc":"Overall"}]')
  })
  x = getSurvey("key", project = "breadwheat", userowner = "gosset",
                language = "en", server = "1000farms")
  expect_s3_class(x, "data.frame")
  expect_equal(x$question_name, "overallperf")
  expect_match(seen$url, "^https://1000farms.climmob.net/api/getListOfQuestionsByProject")
  body = jsonlite::fromJSON(seen$query$Body)
  expect_equal(body$project_cod, "breadwheat")
  expect_equal(body$user_owner, "gosset")
  expect_equal(body$lang_code, "en")
})

test_that("the default server is climmob3", {
  seen = NULL
  local_mocked_bindings(.cm_get = function(url, query) {
    seen <<- url
    list(status = 200L, txt = '[{"question_name":"q1"}]')
  })
  getSurvey("key", "p", "u", "en")
  expect_match(seen, "^https://climmob.net/climmob3/api/")
})

test_that("a server error returns NULL with a message", {
  local_mocked_bindings(.cm_get = function(url, query) {
    list(status = 401L, txt = "This Apikey does not exist")
  })
  expect_message(x <- getSurvey("key", "p", "u", "en"), "HTTP 401")
  expect_null(x)
})

test_that("a response that is not JSON returns NULL with a message", {
  local_mocked_bindings(.cm_get = function(url, query) {
    list(status = 200L, txt = "Internal error")
  })
  expect_message(x <- getSurvey("key", "p", "u", "en"), "unexpected response")
  expect_null(x)
})

test_that("a connection failure returns NULL with a message", {
  local_mocked_bindings(.cm_get = function(url, query) stop("Timeout was reached"))
  expect_message(x <- getSurvey("key", "p", "u", "en"), "Could not reach")
  expect_null(x)
})
