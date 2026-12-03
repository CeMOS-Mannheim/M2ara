test_that("mzML data can be loaded with expected properties", {
  skip_if_not(obtain_mzml_data(),
              "Could not obtain mzML test data (figshare WAF may block download).")

  spectra <- MALDIquantForeign::import("mzML", type = "mzML")

  expect_true(MALDIquant::isMassSpectrumList(spectra))
  # the data that ships with the package is a cut-out of the Unger2020 set:
  # two spectra per concentration, one mass window - so the run stays a test
  # and not a benchmark
  expect_length(spectra, 18)
  expect_true(all(vapply(spectra, function(s) length(MALDIquant::mass(s)) > 1000,
                         logical(1))))

  # check valid intensity/mass values
  for (s in spectra) {
    expect_true(all(MALDIquant::mass(s) > 0))
    expect_true(all(MALDIquant::intensity(s) >= 0))
  }

  clean_mzml_data()
})
