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

test_that("the search narrows the table to the matching features", {
  stats <- data.frame(
    mz = c(306.091, 400.2, 500.3),
    mzIdx = 1:3,
    pEC50 = c(1.5, -0.5, 2.5),
    fit = c("4PL", "5PL", "4PL"),
    stringsAsFactors = FALSE
  )

  # nothing typed: everything stays
  expect_equal(nrow(filterStats(stats, "")), 3L)
  expect_equal(nrow(filterStats(stats, "   ")), 3L)
  expect_identical(filterStats(stats, NULL), stats)

  # m/z, model and value are searched, case does not matter
  expect_equal(filterStats(stats, "306")$mzIdx, 1L)
  expect_equal(filterStats(stats, "5pl")$mzIdx, 2L)
  expect_equal(filterStats(stats, "4PL")$mzIdx, c(1L, 3L))
  expect_equal(nrow(filterStats(stats, "nichts")), 0L)

  # the search only removes rows, the columns stay
  expect_equal(names(filterStats(stats, "306")), names(stats))

  # an empty table survives a search
  expect_equal(nrow(filterStats(stats[0, , drop = FALSE], "306")), 0L)
})

test_that("the table data has the checkbox column in front", {
  stats <- data.frame(mz = c(306.091, 400.2), mzIdx = 1:2,
                      pEC50 = c(1.5, -0.5), stringsAsFactors = FALSE)
  data <- resultTableData(stats)

  expect_equal(names(data)[1], "check")
  expect_equal(names(data)[-1], names(stats))
  expect_equal(nrow(data), 2L)
  # the values are the rounded ones the table shows
  expect_equal(data$pEC50, c(1.5, -0.5))
  expect_type(data$check, "character")

  expect_equal(nrow(resultTableData(stats[0, , drop = FALSE])), 0L)
})

test_that("the table is a reactable and knows its columns", {
  skip_if_not_installed("reactable")
  stats <- data.frame(mz = c(306.091, 400.2), mzIdx = 1:2,
                      pEC50 = c(1.5, -0.5),
                      pEC50_low = c(1.4, -0.6), pEC50_high = c(1.6, -0.4),
                      R2 = c(0.99, 0.9), fit = c("4PL", "5PL"),
                      AIC_4PL = c(-100, -90), AIC_5PL = c(-99, -95),
                      AIC_BC = c(NA_real_, -80), stringsAsFactors = FALSE)

  table <- resultTable(stats, plot_ready = TRUE)
  expect_s3_class(table, "reactable")

  # the interval and the model are drawn inside their cell, the values behind
  # them stay in the table so they keep being what is sorted
  columns <- resultTableColumns(resultTableData(stats), stats)
  expect_true(all(c("pEC50", "pEC50_low", "pEC50_high", "fit",
                    "AIC_4PL", "AIC_5PL", "AIC_BC") %in% names(columns)))
  expect_false(isTRUE(columns$pEC50_low$show))
  expect_false(isTRUE(columns$pEC50_high$show))
  expect_false(isTRUE(columns$AIC_4PL$show))
  expect_false(isTRUE(columns$AIC_5PL$show))
  expect_false(isTRUE(columns$AIC_BC$show))
  # pEC50 and fit are drawn by their own cell function
  expect_false(is.null(columns$pEC50$cell))
  expect_false(is.null(columns$fit$cell))
  expect_true(isTRUE(columns$fit$html))

  # without a drc curve there is nothing to choose: the model is plain text
  flat <- stats
  flat$fit <- "none"
  flatColumns <- resultTableColumns(resultTableData(flat), flat)
  expect_null(flatColumns$fit$cell)

  # before data is loaded the table shows what it will hold
  placeholder <- resultTable(stats, plot_ready = "FALSE")
  expect_s3_class(placeholder, "reactable")
})

test_that("a column filter works like the filter row of a table", {
  stats <- data.frame(
    mz = c(306.091, 855.5, 901.2, 1200.4),
    mzIdx = 1:4,
    R2 = c(0.95, 0.72, 0.4, 0.99),
    log2FC = c(-2.5, 1.4, 0.2, 3.1),
    pEC50 = c(1.5, -0.5, NA, 2.5),
    fit = c("4PL", "5PL", "4PL", "none"),
    stringsAsFactors = FALSE
  )

  # an empty field and "All" do not restrict anything
  expect_equal(nrow(filterStats(stats, "", list(mz = ""))), 4L)
  expect_equal(nrow(filterStats(stats, "", list(mz = "All"))), 4L)
  expect_equal(nrow(filterStats(stats, "", NULL)), 4L)

  # plain text is contained in the value, as in the table before
  expect_equal(filterStats(stats, "", list(mz = "306"))$mzIdx, 1L)
  expect_equal(filterStats(stats, "", list(fit = "4PL"))$mzIdx, c(1L, 3L))
  expect_equal(nrow(filterStats(stats, "", list(fit = "bc"))), 0L)

  # a comparison
  expect_equal(filterStats(stats, "", list(R2 = "> 0.7"))$mzIdx, c(1L, 2L, 4L))
  expect_equal(filterStats(stats, "", list(log2FC = ">1"))$mzIdx, c(2L, 4L))
  expect_equal(filterStats(stats, "", list(log2FC = "< 0"))$mzIdx, 1L)
  expect_equal(filterStats(stats, "", list(fit = "= 4PL"))$mzIdx, c(1L, 3L))
  expect_equal(filterStats(stats, "", list(fit = "!= 4PL"))$mzIdx, c(2L, 4L))

  # a range, in both orders
  expect_equal(filterStats(stats, "", list(mz = "800-1000"))$mzIdx, c(2L, 3L))
  expect_equal(filterStats(stats, "", list(mz = "1000:800"))$mzIdx, c(2L, 3L))

  # a feature without a value drops out of a numeric condition
  expect_equal(filterStats(stats, "", list(pEC50 = "> 0"))$mzIdx, c(1L, 4L))

  # several columns are combined with AND
  expect_equal(filterStats(stats, "",
                           list(fit = "4PL", R2 = "> 0.5"))$mzIdx, 1L)
  expect_equal(nrow(filterStats(stats, "",
                                list(fit = "4PL", R2 = "> 0.99"))), 0L)

  # search and filter work together
  expect_equal(filterStats(stats, "306", list(R2 = "> 0.9"))$mzIdx, 1L)
  expect_equal(nrow(filterStats(stats, "855", list(R2 = "> 0.9"))), 0L)

  # a column that is not in the table is ignored
  expect_equal(nrow(filterStats(stats, "", list(gibtEsNicht = "1"))), 4L)
})

test_that("the columns that can be filtered are the ones in the table", {
  stats <- data.frame(mz = 1, mzIdx = 1, pEC50 = 1, R2 = 1,
                      systematic_error = 1, log2FC = 1, FS = 1, FV = 1,
                      FZ = 1, CRS = 1, fit = "4PL",
                      pEC50_low = 1, pEC50_high = 1, AIC_4PL = 1,
                      cluster = "A", stringsAsFactors = FALSE)

  columns <- resultFilterColumns(stats)
  expect_equal(columns[1], "mz")
  expect_true(all(c("R2", "log2FC", "fit") %in% columns))
  # a column that comes later - the cluster label - gets a field as well
  expect_true("cluster" %in% columns)
  # the columns drawn inside another cell stay without a field of their own
  expect_false(any(c("pEC50_low", "pEC50_high", "AIC_4PL", "check") %in% columns))

  # the example in a field fits the column
  expect_equal(filterHint("mz"), "800-900")
  expect_match(filterHint("R2"), "^>")
  expect_equal(filterHint("fit"), "4PL")
})


test_that("a filter that is still being typed does not empty the table", {
  stats <- data.frame(
    mz = c(306.091, 855.5, 901.2, 1200.4),
    mzIdx = 1:4,
    R2 = c(0.95, 0.72, 0.4, 0.99),
    stringsAsFactors = FALSE
  )

  # "800-" means "from 800 on", "-900" means "up to 900"
  expect_equal(filterStats(stats, "", list(mz = "800-"))$mzIdx, c(2L, 3L, 4L))
  expect_equal(filterStats(stats, "", list(mz = "-900"))$mzIdx, c(1L, 2L))
  expect_equal(filterStats(stats, "", list(mz = "800-1000"))$mzIdx, c(2L, 3L))
  # a single "-" or ":" does not restrict anything
  expect_equal(nrow(filterStats(stats, "", list(mz = "-"))), 4L)
  expect_equal(nrow(filterStats(stats, "", list(mz = ":"))), 4L)

  # a filter that matches nothing gives an empty table with columns, not a
  # table without columns (a widget cannot draw that)
  empty <- filterStats(stats, "", list(mz = "gibtsnicht"))
  expect_equal(nrow(empty), 0L)
  expect_equal(names(resultTableData(empty)), names(resultTableData(stats)))
  expect_s3_class(resultTable(empty, plot_ready = TRUE), "reactable")
  expect_equal(nrow(resultTableData(stats[0, , drop = FALSE])), 0L)
  expect_true("mz" %in% names(resultTableData(stats[0, , drop = FALSE])))
})
