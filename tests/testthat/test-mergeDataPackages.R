dbData = readRDS(system.file("extdata",
  "CH_Sempach_2024_SEP24_25_DataExtract.rds",
  package = "birdscanR"
))
packageMetadata = yaml::read_yaml(system.file("extdata", "dataPackage", "metadataTemplate.yaml",
  package = "birdscanR"
))
dayPackage = function(campaignID, day, ...) {
  md = packageMetadata
  extra = list(campaignID = campaignID, ...)
  md[names(extra)] = extra
  createDataPackage(dbData,
    metadata = md,
    timeRangeTargetTZ = paste(day, c("00:00", "23:59"))
  )
}
day1 = dayPackage("CH_Sempach_2024_day1", "2024-09-24")
day2 = dayPackage("CH_Sempach_2024_day2", "2024-09-25",
  id = "https://doi.org/10.5281/zenodo.511",
  contributors = list(
    packageMetadata$contributors[[1]],
    list(title = "Baptiste Schmid", roles = list("DataCollector"), embargoRequestType = 2)
  )
)

test_that("mergeDataPackages() merges the resources with campaignID and composite keys", {
  merged = mergeDataPackages(list(day1, day2))
  expect_s3_class(merged, "mr1dp")
  expect_identical(frictionless::resources(merged), frictionless::resources(day1))
  for (r in frictionless::resources(day1)) {
    df = frictionless::read_resource(merged, r)
    expect_identical(names(df)[1], "campaignID")
    expect_identical(
      nrow(df),
      nrow(frictionless::read_resource(day1, r)) + nrow(frictionless::read_resource(day2, r))
    )
  }
  expect_identical(as.character(frictionless::get_schema(merged, "echo_data")$primaryKey), c("campaignID", "echo"))
  fk = frictionless::get_schema(merged, "echo_data")$foreignKeys[[1]]
  expect_identical(as.character(fk$fields), c("campaignID", "protocolID"))
  expect_identical(as.character(fk$reference$fields), c("campaignID", "protocolID"))

  # Metadata of each campaign, combined contributors and sources
  expect_named(merged[["mr1dp:campaigns"]], c("CH_Sempach_2024_day1", "CH_Sempach_2024_day2"))
  expect_identical(merged[["mr1dp:campaigns"]][[2]]$id, "https://doi.org/10.5281/zenodo.511")
  expect_identical(vapply(merged$contributors, function(x) x$title, ""), c("Birgen Haest", "Baptiste Schmid"))
  expect_length(merged$sources, 2)
  expect_identical(merged$temporal, list(start = "2024-09-24", end = "2024-09-25"))

  # The merged package can be written to disk
  outDir = withr::local_tempdir()
  frictionless::write_package(merged, outDir)
  written = suppressMessages(frictionless::read_package(file.path(outDir, "datapackage.json")))
  expect_identical(
    nrow(frictionless::read_resource(written, "protocol_data")),
    nrow(frictionless::read_resource(merged, "protocol_data"))
  )
})

test_that(".mergeSchemas() keeps all fields and adds campaignID to the keys", {
  s1 = list(fields = list(list(name = "a", type = "integer"), list(name = "b", type = "string")), primaryKey = "a")
  s2 = list(fields = list(list(name = "a", type = "integer"), list(name = "c", type = "number")), primaryKey = "a")
  merged = birdscanR:::.mergeSchemas(list(s1, s2))
  expect_identical(vapply(merged$fields, function(f) f$name, ""), c("campaignID", "a", "b", "c"))
  expect_identical(unclass(merged$primaryKey), c("campaignID", "a"))
  expect_null(merged$foreignKeys)
})

test_that("mergeDataPackages() checks its input", {
  expect_error(mergeDataPackages(day1), "list of MR1 data packages")
  expect_error(mergeDataPackages(list(day1, "x")), "must be data packages")
  expect_error(mergeDataPackages(list(day1, day1)), "Duplicated: CH_Sempach_2024_day1")
  merged = mergeDataPackages(list(day1, day2))
  expect_error(mergeDataPackages(list(merged, day1)), "cannot be merged again")
})
