make_cm = function(geotrial, id = "test") {
  n = length(geotrial)
  structure(
    list(
      project = list(project_id = id),
      combination = list(elements = list(list(technology_name = list("crop")))),
      data = data.frame(
        reg_gender = rep(c("1", "2"), length.out = n),
        submitted_date = sprintf("2026-01-%02d", seq_len(n)),
        reg_geotrial = geotrial,
        stringsAsFactors = FALSE
      )
    ),
    class = "CM_list"
  )
}

test_that("exportTrialMetadata drops (0, 0) points from both bounding box axes", {
  cm = make_cm(c("60.80 11.10 0 0", "0 0 0 0", "61.20 11.50 0 0"))
  bbox = exportTrialMetadata(cm)$geoLocation$boundingBox
  expect_equal(bbox, list(xmin = 11.1, xmax = 11.5, ymin = 60.8, ymax = 61.2))
})

test_that("exportTrialMetadata excludes (0, 0) in southern hemisphere", {
  cm_south = make_cm(c("-20.40 -45.20 0 0", "0 0 0 0", "-18.60 -43.10 0 0"), id = "south")
  bbox_south = exportTrialMetadata(cm_south)$geoLocation$boundingBox
  expect_equal(bbox_south, list(xmin = -45.2, xmax = -43.1, ymin = -20.4, ymax = -18.6))
})

test_that("exportTrialMetadata preserves single-zero and NA-paired coordinates", {
  cm_axis = make_cm(c("0 12.30 0 0", "5.40 0 0 0", "0 0 0 0"), id = "axis")
  bbox_axis = exportTrialMetadata(cm_axis)$geoLocation$boundingBox
  expect_equal(bbox_axis, list(xmin = 0, xmax = 12.3, ymin = 0, ymax = 5.4))

  cm_lon_zero = make_cm(c("NA 0 0 0", "5.40 12.30 0 0"), id = "lon-zero")
  bbox_lon_zero = exportTrialMetadata(cm_lon_zero)$geoLocation$boundingBox
  expect_equal(bbox_lon_zero, list(xmin = 0, xmax = 12.3, ymin = 5.4, ymax = 5.4))

  cm_lat_zero = make_cm(c("0 NA 0 0", "5.40 12.30 0 0"), id = "lat-zero")
  bbox_lat_zero = exportTrialMetadata(cm_lat_zero)$geoLocation$boundingBox
  expect_equal(bbox_lat_zero, list(xmin = 12.3, xmax = 12.3, ymin = 0, ymax = 5.4))
})
