dbData = readRDS(system.file("extdata",
  "CH_Sempach_2024_SEP24_25_DataExtract.rds",
  package = "birdscanR"
))
settings = list(
  pulseTypeSelection = "S", classSelection = c("passerine_type", "insect"),
  classProbCutOff = 0.2, altitudeRange_AGL = c(50, 1000)
)
filterQuietly = function(...) suppressMessages(suppressWarnings(do.call(filterData, c(list(...), settings))))

test_that("filterData() filters a whole extract and keeps the other tables", {
  tables = filterQuietly(echoData = dbData$echoData, protocolData = dbData$protocolData)
  extract = filterQuietly(dbExtract = dbData)

  expect_identical(names(tables), c("echoData", "protocolData", "filtersApplied"))
  expect_identical(names(extract), c(names(dbData), "filtersApplied"))
  expect_identical(extract$echoData, tables$echoData)
  expect_identical(extract$protocolData, tables$protocolData)
  for (table in setdiff(names(dbData), c("echoData", "protocolData"))) {
    expect_identical(extract[[table]], dbData[[table]], label = table)
  }
  expect_lt(nrow(extract$echoData), nrow(dbData$echoData))
})

test_that("filterData() records the filter settings of each step", {
  once = filterQuietly(dbExtract = dbData)
  expect_length(once$filtersApplied, 1)
  step = once$filtersApplied[[1]]
  expect_identical(step$classSelection, settings$classSelection)
  expect_identical(step$classProbCutOff, 0.2)
  expect_identical(step$altitudeRange_AGL, c(50, 1000))
  expect_identical(step$pulseTypeSelection, "S")
  expect_identical(step$targetTimeZone, dbData$TimeZone$targetTimeZone)
  expect_false(step$manualBlindTimes)
  expect_false(step$echoValidator)

  # Filtering again adds a step
  twice = suppressMessages(filterData(dbExtract = once, altitudeRange_AGL = c(100, 500)))
  expect_length(twice$filtersApplied, 2)
  expect_identical(twice$filtersApplied[[1]], step)
  expect_identical(twice$filtersApplied[[2]]$altitudeRange_AGL, c(100, 500))
  # A single step stored as named list (e.g. written by hand) is kept as first step
  manual = once
  manual$filtersApplied = step
  expect_identical(suppressMessages(filterData(dbExtract = manual))$filtersApplied[[1]], step)
})

test_that("filterData() checks its input", {
  expect_error(filterData(dbExtract = dbData, echoData = dbData$echoData), "not both")
  expect_error(filterData(dbExtract = list(a = 1)), "must be a list created by extractDbData")
  expect_error(
    filterData(dbExtract = dbData, targetTimeZone = "Europe/Zurich"),
    "differs from the target time zone of 'dbExtract'"
  )
})
