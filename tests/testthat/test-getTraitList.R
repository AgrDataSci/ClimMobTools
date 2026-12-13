test_that("only the final ranking suffix is removed from trait names", {
  d = data.frame(harvest_postharvest_pos = c("A", "B", "A"),
                 harvest_postharvest_neg = c("C", "A", "A"))
  trait = getTraitList(d, c("_pos", "_neg"))[[1]]

  expect_identical(trait$trait, "harvest_postharvest")
  expect_identical(trait$trait_label, "harvest_postharvest")
  expect_identical(trait$string, names(d))
  expect_equal(unname(trait$keep), c(TRUE, TRUE, FALSE))
})

test_that("exported ranks keep the collection moment and postharvest trait", {
  skip_if_not_installed("PlackettLuce")
  d = data.frame(project_id = "trial", package_id = 1:2,
                 package_item_A = "X", package_item_B = "Y", package_item_C = "Z",
                 harvest_postharvest_pos = c("A", "B"),
                 harvest_postharvest_neg = c("C", "A"),
                 stringsAsFactors = FALSE)
  ranks = exportTricotRanks(d)

  expect_equal(ranks$collection_moment, rep("harvest", 6))
  expect_equal(ranks$trait, rep("postharvest", 6))
  expect_equal(as.numeric(ranks$value), c(1, 2, 3, 3, 1, 2))
})
