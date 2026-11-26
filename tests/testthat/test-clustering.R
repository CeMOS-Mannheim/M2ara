test_that("the curves are prepared for the clustering", {
  res <- MALDIcellassay::Blank2022res
  curves <- curveClusterData(res)

  expect_s3_class(curves, "data.frame")
  expect_true(all(c("mzIdx", "x", "y") %in% names(curves)))
  # normalised to 0..1 per feature
  expect_true(min(curves$y) >= 0 && max(curves$y) <= 1)

  # only a processed dataset has curve fits to cluster
  expect_error(curveClusterData(MALDIcellassay::Blank2022spec))
})

test_that("flat curves are set apart instead of being dropped", {
  res <- MALDIcellassay::Blank2022res
  curves <- curveClusterData(res)

  # every feature is either clustered or reported as flat, none disappears
  clustered <- unique(curves$mzIdx)
  flat <- attr(curves, "flat")
  fits <- MALDIcellassay::getCurveFits(res)

  expect_equal(length(clustered) + length(flat), length(fits))
  expect_equal(length(intersect(clustered, flat)), 0L)
  expect_equal(attr(curves, "features"), length(clustered))

  # a curve that does not rise above its own noise is flat, not clustered
  flatCurves <- MALDIcellassay::getFittedCurve(res)
  for (idx in flat) {
    d <- flatCurves[flatCurves$mzIdx == idx, ]
    sigma <- MALDIcellassay:::.getSigmaFit(res, idx = idx)
    expect_true(diff(range(d$intensity, na.rm = TRUE)) <= 2 * sigma + 1e-9)
  }
})

test_that("clustering from the prepared data matches the convenience function", {
  res <- MALDIcellassay::Blank2022res
  curves <- curveClusterData(res)

  fromData <- clusterCurvesFromData(curves, nClusters = 4, centroidMethod = "mean")
  expect_length(fromData, 3L)  # k = 2, 3, 4

  assignments <- extractLaClusters(fromData, k = 3)
  expect_equal(nrow(assignments), length(unique(curves$mzIdx)))
  expect_true(all(as.integer(assignments$cluster) %in% 1:3))

  # the same input gives the same clusters (fixed seed)
  again <- clusterCurvesFromData(curves, nClusters = 4, centroidMethod = "mean")
  expect_equal(extractLaClusters(again, k = 3)$cluster, assignments$cluster)
})

test_that("progress is reported while clustering", {
  res <- MALDIcellassay::Blank2022res
  curves <- curveClusterData(res)

  stages <- character(0)
  clusterCurvesFromData(curves, nClusters = 3, centroidMethod = "mean",
                        progress = function(step) stages <<- c(stages, step))

  # one stage per k, so the app can show how many are done
  expect_equal(stages[1:2], c("curves", "distances"))
  expect_match(stages[3:4], "^clustering [12]/2 \\(k = [23]\\)$")
  expect_equal(tail(stages, 1), "done")
})

test_that("the clustering runs in a background process", {
  skip_on_cran()

  res <- MALDIcellassay::Blank2022res
  curves <- curveClusterData(res)

  job <- clusterCurvesAsync(curves, nClusters = 3, centroidMethod = "mean")
  on.exit(clusterJobCleanup(job), add = TRUE)

  for (i in seq_len(300)) {
    if (clusterJobDone(job)) break
    Sys.sleep(0.5)
  }

  models <- clusterJobResult(job)
  expect_length(models, 2L)
})


test_that("the flat curves join the cluster labels of the table", {
  clusters <- tibble::tibble(
    mzIdx = c(2, 5, 9),
    cluster = factor(c("1", "2", "1"), levels = c("1", "2"))
  )

  # the factor becomes text, the flat curves are the group 0
  joined <- clustersWithFlat(clusters, c(1, 3))
  expect_type(joined$cluster, "character")
  expect_equal(nrow(joined), 5L)
  expect_equal(sort(joined$mzIdx), c(1, 2, 3, 5, 9))
  expect_equal(joined$cluster[joined$mzIdx == 1], "0")
  expect_equal(joined$cluster[joined$mzIdx == 3], "0")
  expect_equal(joined$cluster[joined$mzIdx == 2], "1")

  # without flat curves nothing is added
  alone <- clustersWithFlat(clusters, numeric(0))
  expect_equal(nrow(alone), 3L)
  expect_type(alone$cluster, "character")
})
