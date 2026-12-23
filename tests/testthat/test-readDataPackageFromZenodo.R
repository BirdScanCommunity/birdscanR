dbData = readRDS(system.file("extdata",
  "CH_Sempach_2024_SEP24_25_DataExtract.rds",
  package = "birdscanR"
))
packageMetadata = yaml::read_yaml(system.file("extdata", "dataPackage", "metadataTemplate.yaml",
  package = "birdscanR"
))

# Write a data package of one day of the example data to disk
writeDayPackage = function(dir, campaignID, day) {
  createDataPackage(dbData,
    metadata = utils::modifyList(packageMetadata, list(campaignID = campaignID)),
    timeRangeTargetTZ = paste(day, c("00:00", "23:59")),
    outputDirPath = dir
  )
  file.path(dir, campaignID)
}

# Zenodo record (records API) of the files in `dir`
zenodoPackageRecord = function(id, concept, dir, isPartOf = character(0), version = "1.0.0") {
  files = list.files(dir)
  list(
    id = id, doi = paste0("10.5072/zenodo.", id), conceptdoi = paste0("10.5072/zenodo.", concept),
    metadata = list(
      title = paste("Campaign", id), version = version, publication_date = "2026-11-20",
      access_right = "open",
      related_identifiers = lapply(isPartOf, function(x) list(identifier = x, relation = "isPartOf", scheme = "doi"))
    ),
    files = lapply(files, function(f) {
      list(
        key = f, checksum = paste0("md5:", unname(tools::md5sum(file.path(dir, f)))),
        links = list(self = paste0(base, "/api/records/", id, "/files/", f, "/content"))
      )
    })
  )
}

test_that("readDataPackageFromZenodo() downloads and reads a package, and reuses downloaded files", {
  skip_if_not_installed("httr2")
  sourceDir = writeDayPackage(withr::local_tempdir(), "CH_Sempach_2024", "2024-09-24")
  record = zenodoPackageRecord(501, 500, sourceDir, isPartOf = "10.5072/zenodo.200")
  log = newLog()
  httr2::local_mocked_responses(mockRouter(log, list(
    "GET /api/records/500$" = function(req) record
  )))
  downloads = character(0)
  local_mocked_bindings(.zenodoDownload = function(url, token, path, checksum) {
    downloads <<- c(downloads, basename(path))
    file.copy(file.path(sourceDir, basename(path)), path, overwrite = TRUE)
  })

  outDir = withr::local_tempdir()
  expect_message(
    package <- readDataPackageFromZenodo("https://doi.org/10.5072/zenodo.500", outputDirPath = outDir, sandbox = TRUE, token = ""),
    "Read CH_Sempach_2024 \\(version 1.0.0, 10.5072/zenodo.501\\)"
  )
  expect_s3_class(package, "mr1dp")
  expect_setequal(downloads, list.files(sourceDir))
  expect_true(file.exists(file.path(outDir, "zenodo_501", "datapackage.json")))
  zenodo = package[["mr1dp:zenodo"]]
  expect_identical(zenodo$doi, "10.5072/zenodo.501")
  expect_identical(zenodo$conceptDoi, "10.5072/zenodo.500")
  expect_identical(as.character(zenodo$isPartOf), "10.5072/zenodo.200")
  expect_true(zenodo$sandbox)
  expect_gt(nrow(frictionless::read_resource(package, "echo_data")), 0)

  # The files are not downloaded again, unless overwrite = TRUE
  downloads = character(0)
  suppressMessages(readDataPackageFromZenodo(500, outputDirPath = outDir, sandbox = TRUE, token = ""))
  expect_length(downloads, 0)
  suppressMessages(readDataPackageFromZenodo(500, outputDirPath = outDir, sandbox = TRUE, token = "", overwrite = TRUE))
  expect_setequal(downloads, list.files(sourceDir))

  # No token: anonymous request
  expect_null(log$requests[[1]]$headers$Authorization)
})

test_that("readDataPackageFromZenodo() reads collections, merged or as list", {
  skip_if_not_installed("httr2")
  tmp = withr::local_tempdir()
  dir1 = writeDayPackage(tmp, "CH_Sempach_2024_day1", "2024-09-24")
  dir2 = writeDayPackage(tmp, "CH_Sempach_2024_day2", "2024-09-25")
  membersFile = file.path(tmp, "members.csv")
  utils::write.csv(data.frame(conceptDoi = c("https://doi.org/10.5072/zenodo.500", "https://doi.org/10.5072/zenodo.510")),
    membersFile,
    row.names = FALSE
  )
  collection = list(
    id = 201, doi = "10.5072/zenodo.201", conceptdoi = "10.5072/zenodo.200",
    metadata = list(title = "Owner collection", version = "1.0.0"),
    files = list(list(key = "members.csv", links = list(self = paste0(base, "/api/records/201/files/members.csv/content"))))
  )
  httr2::local_mocked_responses(mockRouter(newLog(), list(
    "GET /api/records/200$" = function(req) collection,
    "GET /api/records/500$" = function(req) zenodoPackageRecord(501, 500, dir1),
    "GET /api/records/510$" = function(req) zenodoPackageRecord(511, 510, dir2)
  )))
  local_mocked_bindings(.zenodoDownload = function(url, token, path, checksum) {
    source = if (grepl("/201/", url)) membersFile else file.path(if (grepl("/501/", url)) dir1 else dir2, basename(path))
    file.copy(source, path, overwrite = TRUE)
  })

  outDir = withr::local_tempdir()
  merged = suppressMessages(readDataPackageFromZenodo("10.5072/zenodo.200", outputDirPath = outDir, sandbox = TRUE))
  expect_s3_class(merged, "mr1dp")
  expect_named(merged[["mr1dp:campaigns"]], c("CH_Sempach_2024_day1", "CH_Sempach_2024_day2"))
  echoData = frictionless::read_resource(merged, "echo_data")
  expect_setequal(unique(echoData$campaignID), c("CH_Sempach_2024_day1", "CH_Sempach_2024_day2"))
  expect_identical(merged[["mr1dp:campaigns"]][[2]][["mr1dp:zenodo"]]$doi, "10.5072/zenodo.511")

  packages = suppressMessages(readDataPackageFromZenodo("10.5072/zenodo.200", outputDirPath = outDir, sandbox = TRUE, merge = FALSE))
  expect_named(packages, c("CH_Sempach_2024_day1", "CH_Sempach_2024_day2"))
  expect_s3_class(packages[[1]], "mr1dp")

  # A package listed again (also through the collection) is read once
  again = suppressMessages(readDataPackageFromZenodo(c("10.5072/zenodo.200", "10.5072/zenodo.500"), outputDirPath = outDir, sandbox = TRUE, merge = FALSE))
  expect_length(again, 2)
})

test_that("readDataPackageFromZenodo() skips records under embargo and refuses other records", {
  skip_if_not_installed("httr2")
  sourceDir = writeDayPackage(withr::local_tempdir(), "CH_Sempach_2024", "2024-09-24")
  embargoed = list(
    id = 521, doi = "10.5072/zenodo.521", conceptdoi = "10.5072/zenodo.520", files = list(),
    metadata = list(
      access_right = "embargoed", embargo_date = "2029-09-25",
      notes = "During the embargo, request the data from: Birgen Haest."
    )
  )
  other = list(
    id = 531, doi = "10.5072/zenodo.531", metadata = list(access_right = "open"),
    files = list(list(key = "data.csv", links = list(self = "x")))
  )
  httr2::local_mocked_responses(mockRouter(newLog(), list(
    "GET /api/records/500$" = function(req) zenodoPackageRecord(501, 500, sourceDir),
    "GET /api/records/520$" = function(req) embargoed,
    "GET /api/records/530$" = function(req) other,
    "GET /api/records/540$" = function(req) httr2::response_json(status_code = 404, body = list(message = "Not found"))
  )))
  local_mocked_bindings(.zenodoDownload = function(url, token, path, checksum) file.copy(file.path(sourceDir, basename(path)), path, overwrite = TRUE))
  outDir = withr::local_tempdir()

  expect_error(readDataPackageFromZenodo(520, outputDirPath = outDir, sandbox = TRUE), "under embargo until 2029-09-25.*Birgen Haest")
  expect_warning(
    package <- suppressMessages(readDataPackageFromZenodo(c(500, 520), outputDirPath = outDir, sandbox = TRUE)),
    "1 record\\(s\\) skipped"
  )
  expect_identical(package$campaignID, "CH_Sempach_2024")
  expect_error(readDataPackageFromZenodo(530, outputDirPath = outDir, sandbox = TRUE), "neither an MR1 data package")
  expect_error(readDataPackageFromZenodo(540, outputDirPath = outDir, sandbox = TRUE), "not a published Zenodo record in the sandbox")
  expect_error(readDataPackageFromZenodo("https://doi.org/10.1111/ecog.04025"), "Not a Zenodo DOI")
})
