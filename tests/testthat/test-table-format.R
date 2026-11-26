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

test_that("the column filters survive a redraw", {
  data <- cbind(tibble::tibble(" " = rep("", 3)),
                tibble::tibble(mz = c(306.1, 400.2, 500.3), mzIdx = 1:3,
                               fit = c("4PL", "5PL", "BC"),
                               AIC_4PL = 1, AIC_5PL = 2, AIC_BC = 3))
  stats <- tibble::tibble(mz = c(306.1, 400.2, 500.3),
                          fit = c("4PL", "5PL", "BC"))

  typed <- rep(NA_character_, ncol(data))
  typed[2] <- "306"
  opts <- mzTableOptions(data, stats, search_cols = typed)
  expect_length(opts$searchCols, ncol(data))
  expect_equal(opts$searchCols[[2L]]$search, "306")
  expect_null(opts$searchCols[[1L]])

  # nothing typed: no search state at all
  empty <- mzTableOptions(data, stats, search_cols = rep(NA_character_, ncol(data)))
  expect_true(all(vapply(empty$searchCols, is.null, logical(1))))

  # a vector that does not match the columns is ignored
  expect_null(mzTableOptions(data, stats, search_cols = "306")$searchCols)
})
