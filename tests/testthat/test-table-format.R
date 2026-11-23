test_that("the table shows readable numbers", {
  stats <- data.frame(
    mz = c(208.11398512, 500.1234567),
    pEC50 = c(1.234567, 2.345678),
    pEC50_low = c(1.11, 2.22),
    pEC50_high = c(1.35, 2.47),
    R2 = c(0.987654321, 0.5),
    FZ = c(0.6666666, 0.1),
    FV = c(1.23456, 0.999),
    SNR = c(3.14159, 12.987),
    log2FC = c(2.34567, -1.23456),
    CRS = c(99.87654, 12.34567),
    check.names = FALSE
  )

  shown <- displayStats(stats)

  # m/z keeps its decimals, SNR only one
  expect_equal(shown$mz, c(208.1140, 500.1235))
  expect_equal(shown$SNR, c(3.1, 13.0))
  expect_equal(shown$pEC50, c(1.23, 2.35))
  # the interval of the effect concentration is rounded like the value itself
  expect_equal(shown$pEC50_low, c(1.11, 2.22))
  expect_equal(shown$pEC50_high, c(1.35, 2.47))
  expect_equal(shown$R2, c(0.988, 0.500))
  expect_equal(shown$FZ, c(0.67, 0.10))
  expect_equal(shown$FV, c(1.23, 1.00))
  expect_equal(shown$log2FC, c(2.35, -1.23))
  expect_equal(shown$CRS, c(99.88, 12.35))

  # the column names stay exactly as they are
  expect_equal(names(shown), names(stats))

  # the values behind the table are untouched
  expect_equal(stats$mz[1], 208.11398512)

  # nothing happens for an empty table
  expect_equal(nrow(displayStats(data.frame())), 0L)
})

test_that("the statistics carry the interval of the drc engine", {
  skip_if_not_installed("drc")
  res <- suppressWarnings(
    fitCurve(spec = MALDIcellassay::Blank2022spec,
             SinglePointRecal = TRUE, normMz = 760.585,
             alignTol = 0.1, normTol = 0.1,
             varFilterMethod = "mean", normMeth = "mz",
             verbose = FALSE, fitEngine = "drc")
  )
  stats <- getStatistics(res)
  expect_true(all(c("pEC50", "pEC50_low", "pEC50_high") %in% names(stats)))
  # the interval is next to the value, so sorting by pEC50 is unaffected
  expect_equal(match(c("pEC50", "pEC50_low", "pEC50_high"), names(stats)),
               c(3L, 4L, 5L))

  ok <- is.finite(stats$pEC50) & is.finite(stats$pEC50_low) & is.finite(stats$pEC50_high)
  expect_true(any(ok))
  expect_true(all(stats$pEC50[ok] >= stats$pEC50_low[ok]))
  expect_true(all(stats$pEC50[ok] <= stats$pEC50_high[ok]))
})
