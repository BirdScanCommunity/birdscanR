dbData = readRDS(system.file("extdata",
  "CH_Sempach_2024_SEP24_25_DataExtract.rds",
  package = "birdscanR"
))
packageMetadata = yaml::read_yaml(system.file("extdata", "dataPackage", "metadataTemplate.yaml",
  package = "birdscanR"
))
timeRange = c("2024-09-24 00:00", "2024-09-25 23:59")

# Manual blind times of the example data
manualFile = withr::local_tempfile(fileext = ".csv")
data(manualBlindTimes, package = "birdscanR", envir = environment())
utils::write.table(manualBlindTimes, file = manualFile, sep = ",", row.names = FALSE, col.names = FALSE)
cManualBlindTimes = loadManualBlindTimes(manualFile, blindTimesTZ = "Etc/GMT0", targetTZ = "Etc/GMT0")

# Packages on disk, without and with the manual blind times
packageDir = withr::local_tempdir()
writePackage = function(campaignID, manual = NULL, range = timeRange) {
  md = packageMetadata
  md$campaignID = campaignID
  createDataPackage(dbData,
    metadata = md, manualBlindTimes = manual, timeRangeTargetTZ = range,
    outputDirPath = packageDir
  )
  file.path(packageDir, campaignID)
}
plainDir = writePackage("CH_Sempach_2024")
manualDir = writePackage("CH_Sempach_2024_manual", cManualBlindTimes)

mtrSettings = list(
  classSelection = c("passerine_type", "insect"), altitudeRange = c(25, 1025), altitudeBinSize = 100,
  timeRange = timeRange, timeBinDuration_sec = 3600, computeAltitudeDistribution = FALSE
)
runMTR = function(...) suppressMessages(suppressWarnings(do.call(computeMTR, c(list(...), mtrSettings))))

test_that("computeMTR() on a data package gives the MTR of the database extract", {
  fromExtract = runMTR(
    dbName = "CH_Sempach_2024", echoes = dbData$echoData, timeZone = "Etc/GMT0",
    sunriseSunset = dbData$sunriseSunset, protocolData = dbData$protocolData,
    visibilityData = dbData$visibilityData, manualBlindTimes = cManualBlindTimes
  )
  fromPackage = runMTR(dataPackage = manualDir)
  expect_equal(fromPackage, fromExtract, ignore_attr = TRUE)
  expect_setequal(as.character(unique(fromPackage$timeChunkDate)), c("2024-09-24", "2024-09-25"))

  # The package object (read from disk) works the same as its path
  package = suppressMessages(frictionless::read_package(file.path(manualDir, "datapackage.json")))
  expect_equal(runMTR(dataPackage = package), fromExtract, ignore_attr = TRUE)
})

test_that("manual blind times added to a package give the same result as a package built with them", {
  campaign = birdscanR:::.dataPackageCampaigns(plainDir)[[1]]
  withManual = birdscanR:::.dataPackageCampaigns(manualDir)[[1]]
  expect_message(
    added <- birdscanR:::.addManualBlindTimes(campaign$blindTimes, cManualBlindTimes, campaign$protocolData),
    "Adding 3 manual blind time"
  )
  expect_equal(added, withManual$blindTimes, ignore_attr = TRUE)
  expect_equal(runMTR(dataPackage = plainDir, manualBlindTimes = cManualBlindTimes), runMTR(dataPackage = manualDir),
    ignore_attr = TRUE
  )

  # Blind times already in the package are not added again; overlapping parts are left out
  expect_message(
    same <- birdscanR:::.addManualBlindTimes(withManual$blindTimes, cManualBlindTimes, withManual$protocolData),
    "already part of the data package"
  )
  expect_equal(same, withManual$blindTimes, ignore_attr = TRUE)
  longer = cManualBlindTimes[1, ]
  longer$stop_targetTZ = longer$stop_targetTZ + 1800
  expect_message(
    birdscanR:::.addManualBlindTimes(withManual$blindTimes, longer, withManual$protocolData),
    "Adding 1 manual blind time.*parts already in the package left out"
  )
  expect_error(birdscanR:::.addManualBlindTimes(campaign$blindTimes, data.frame(a = 1), campaign$protocolData), "loadManualBlindTimes")
})

test_that(".subtractIntervals() keeps the uncovered parts", {
  t0 = as.POSIXct("2024-09-24 00:00", tz = "UTC")
  x = data.frame(start_targetTZ = t0 + c(0, 1000), stop_targetTZ = t0 + c(100, 1100), type = c("a", "b"))
  cover = data.frame(start_targetTZ = t0 + c(20, 60, 1000), stop_targetTZ = t0 + c(40, 80, 1100))
  out = birdscanR:::.subtractIntervals(x, cover)
  expect_identical(as.numeric(out$start_targetTZ - t0), c(0, 40, 80))
  expect_identical(as.numeric(out$stop_targetTZ - t0), c(20, 60, 100))
  expect_identical(out$type, c("a", "a", "a"))
  expect_identical(nrow(birdscanR:::.subtractIntervals(x, cover[0, ])), 2L)
})

test_that("merged packages are computed per campaign", {
  day1 = writePackage("CH_Sempach_2024_day1", range = c("2024-09-24 00:00", "2024-09-24 23:59"))
  day2 = writePackage("CH_Sempach_2024_day2", range = c("2024-09-25 00:00", "2024-09-25 23:59"))
  read = function(dir) suppressMessages(frictionless::read_package(file.path(dir, "datapackage.json")))
  merged = mergeDataPackages(list(read(day1), read(day2)))
  settings = mtrSettings[setdiff(names(mtrSettings), "timeRange")]
  results = suppressMessages(suppressWarnings(do.call(computeMTR, c(list(dataPackage = merged), settings))))
  expect_named(results, c("CH_Sempach_2024_day1", "CH_Sempach_2024_day2"))
  single = suppressMessages(suppressWarnings(do.call(computeMTR, c(list(dataPackage = day2), settings))))
  expect_equal(results$CH_Sempach_2024_day2, single, ignore_attr = TRUE)

  one = suppressMessages(suppressWarnings(do.call(computeMTR, c(list(dataPackage = merged, campaignID = "CH_Sempach_2024_day1"), settings))))
  expect_s3_class(one, "data.frame")
  expect_error(computeMTR(dataPackage = merged, campaignID = "x"), "Campaign\\(s\\) not in the data package: x")
})

test_that("computeDensity() and createVPTS() run on a data package", {
  density = suppressMessages(suppressWarnings(computeDensity(
    dataPackage = manualDir, classSelection = "passerine_type", altitudeRange = c(25, 1025),
    altitudeBinSize = 100, timeBinDuration_sec = 3600, computeAltitudeDistribution = FALSE
  )))
  expect_gt(nrow(density), 0)
  vptsFile = suppressMessages(suppressWarnings(createVPTS(dataPackage = manualDir, outputDir = withr::local_tempdir())))
  expect_true(all(file.exists(unlist(vptsFile))))
})

test_that("blind-time and data inputs cannot be combined with a data package", {
  expect_error(computeMTR(dataPackage = plainDir, visibilityData = dbData$visibilityData), "comes from the data package.*manualBlindTimes")
  expect_error(computeMTR(dataPackage = plainDir, echoes = dbData$echoData), "'echoes' cannot be combined")
  expect_error(computeMTR(dataPackage = file.path(plainDir, "nothing")), "No data package found")
  expect_error(computeMTR(dataPackage = list(1)), "must be an MR1 data package")
})

test_that("saving blind times needs an output directory", {
  message = "set 'blindTimesOutputDir'"
  expect_error(runMTR(dataPackage = plainDir, saveBlindTimes = TRUE), message)
  expect_error(computeDensity(saveBlindTimes = TRUE), message)
  expect_error(createVPTS(saveBlindTimes = TRUE), message)

  outDir = withr::local_tempdir()
  runMTR(dataPackage = plainDir, saveBlindTimes = TRUE, blindTimesOutputDir = outDir)
  expect_identical(list.files(outDir), "CH_Sempach_2024_overallBlindTimes.rds")
})
