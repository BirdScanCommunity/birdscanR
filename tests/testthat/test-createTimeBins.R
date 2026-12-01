dbData = readRDS(system.file("extdata",
  "CH_Sempach_2024_SEP24_25_DataExtract.rds",
  package = "birdscanR"
))
tz = "Etc/GMT0"

test_that("createTimeBins() covers the whole time range of the data, including the last day", {
  # The sunrise/sunset times of the example extract run from 2024-09-23 to
  # 2024-09-27, i.e. 1 day before and 2 days after the data
  expect_identical(
    format(range(dbData$sunriseSunset$date), "%Y-%m-%d"),
    c("2024-09-23", "2024-09-27")
  )
  timeRange = as.POSIXct(c("2024-09-24 00:00", "2024-09-25 23:59"), tz = tz)
  expect_no_warning(
    timeBins <- birdscanR:::createTimeBins(timeRange, 3600, tz, dbData$sunriseSunset)
  )
  expect_identical(timeBins$start[1], timeRange[1])
  expect_identical(timeBins$stop[nrow(timeBins)], timeRange[2])
  expect_setequal(as.character(unique(timeBins$date)), c("2024-09-24", "2024-09-25"))
  expect_false(anyNA(timeBins$dayOrNight))
  expect_identical(sum(timeBins$duration_sec), as.numeric(difftime(timeRange[2], timeRange[1], units = "secs")))
})

test_that("createTimeBins() shortens a time range beyond the sunrise/sunset data", {
  timeRange = as.POSIXct(c("2024-09-24 00:00", "2024-09-26 12:00"), tz = tz)
  expect_warning(
    timeBins <- birdscanR:::createTimeBins(timeRange, 3600, tz, dbData$sunriseSunset),
    "adjusted to the end of that day"
  )
  expect_identical(timeBins$stop[nrow(timeBins)], as.POSIXct("2024-09-26 00:00", tz = tz))

  timeRange = as.POSIXct(c("2024-09-23 12:00", "2024-09-25 12:00"), tz = tz)
  expect_warning(
    timeBins <- birdscanR:::createTimeBins(timeRange, 3600, tz, dbData$sunriseSunset),
    "starts earlier than 1 day after"
  )
  expect_identical(timeBins$start[1], as.POSIXct("2024-09-24 00:00", tz = tz))
})

test_that("computeMTR() on the database extract computes the last day, in all time bin modes", {
  runMTR = function(...) {
    suppressMessages(computeMTR(
      dbName = "CH_Sempach_2024", echoes = dbData$echoData, classSelection = "passerine_type",
      altitudeRange = c(25, 1025), altitudeBinSize = 1000,
      timeRange = c("2024-09-24 00:00", "2024-09-25 23:59"), timeBinDuration_sec = 3600, timeZone = tz,
      sunriseSunset = dbData$sunriseSunset, protocolData = dbData$protocolData,
      visibilityData = dbData$visibilityData, computeAltitudeDistribution = FALSE, ...
    ))
  }
  mtr = runMTR()
  expect_setequal(as.character(unique(mtr$timeChunkDate)), c("2024-09-24", "2024-09-25"))
  for (mode in c("computePerDayNight", "computePerDayCrepusculeNight")) {
    mtr = do.call(runMTR, stats::setNames(list(TRUE), mode))
    expect_true(any(format(mtr$timeChunkBegin, "%Y-%m-%d", tz = tz) == "2024-09-25"), label = mode)
  }
})
