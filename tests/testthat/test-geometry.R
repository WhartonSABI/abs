test_that("Euclidean corner distance and boundary rule are correct", {
  half_width <- 17 / 24
  edge <- abs_edge_distance_inches(
    half_width + 0.1, 3.1 + 0.1, sz_top = 3.1, sz_bot = 1.5
  )
  expect_equal(edge, 12 * sqrt(0.1^2 + 0.1^2) - 1.45)
  expect_identical(classify_abs_call(c(-0.01, 0, 0.01)),
    c("called_strike", "called_strike", "ball"))
})

