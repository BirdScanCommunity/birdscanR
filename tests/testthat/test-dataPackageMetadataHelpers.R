dbData = readRDS(system.file("extdata",
  "CH_Sempach_2024_SEP24_25_DataExtract.rds",
  package = "birdscanR"
))

test_that("createDataPackageMetadataTemplate() fills in the values derived from the data", {
  metadataFile = withr::local_tempfile(fileext = ".yaml")
  expect_message(
    createDataPackageMetadataTemplate(metadataFile, dbExtract = dbData, countryCode = "ch"),
    "Fill in the contributors"
  )
  lines = readLines(metadataFile)
  expect_false(any(grepl("example for the Sempach test dataset", lines)))
  expect_true(any(grepl("^# Contributors \\(required", lines)))
  md = yaml::read_yaml(metadataFile)
  expect_identical(md$campaignID, "CH_Sempach_2024")
  expect_identical(md$title, "BirdScan MR1 radar data, Sempach (CH), 2024")
  expect_match(md$description, "at Sempach \\(Sempach Besucherzentrum\\) from 2024-09-24 to 2024-09-25")
  expect_identical(md$owner, list(name = "Swiss Ornithological Institute", ror = "https://ror.org/03mcsbr76"))
  expect_null(md$contributors)
  expect_identical(md$version, "1.0.0")
  expect_length(md$licenses, 1)

  # Only the contributors are missing
  problems = suppressMessages(checkDataPackageMetadata(metadataFile))
  expect_identical(problems, "'contributors' is required and must contain at least one contributor.")
})

test_that("createDataPackageMetadataTemplate() without country code leaves the campaign ID empty", {
  data = dbData
  data$siteData$siteName = "Col de Bretolet"
  data$siteData$customer = "Some Institute"
  metadataFile = withr::local_tempfile(fileext = ".yaml")
  expect_message(createDataPackageMetadataTemplate(metadataFile, dbExtract = data), "Fill in 'campaignID'")
  expect_true("# e.g. XX_ColdeBretolet_2024 (XX: country code)" %in% readLines(metadataFile))
  md = yaml::read_yaml(metadataFile)
  expect_null(md$campaignID)
  expect_identical(md$title, "BirdScan MR1 radar data, Col de Bretolet, 2024")
  expect_identical(md$owner, list(name = "Some Institute"))
})

test_that("createDataPackageMetadataTemplate() checks its input", {
  metadataFile = withr::local_tempfile(fileext = ".yaml")
  expect_error(createDataPackageMetadataTemplate(metadataFile, dbExtract = dbData, countryCode = "CHE"), "two-letter")
  expect_error(createDataPackageMetadataTemplate(metadataFile, dbExtract = list(a = 1)), "'siteData' and 'echoData'")
  createDataPackageMetadataTemplate(metadataFile)
  expect_error(createDataPackageMetadataTemplate(metadataFile), "already exists")
})

test_that("checkDataPackageMetadata() checks package and collection metadata", {
  template = system.file("extdata", "dataPackage", "metadataTemplate.yaml", package = "birdscanR")
  expect_message(problems <- checkDataPackageMetadata(template), "data package metadata are valid")
  expect_length(problems, 0)

  md = yaml::read_yaml(template)
  md$version = NULL
  md$contributors[[1]]$roles = list("Boss")
  expect_message(problems <- checkDataPackageMetadata(md), "not valid:\n- 'version' is required")
  expect_length(problems, 3)

  collection = system.file("extdata", "dataPackage", "collectionMetadataTemplate.yaml", package = "birdscanR")
  expect_message(checkDataPackageMetadata(collection), "collection metadata are valid")
  expect_error(checkDataPackageMetadata(file.path(tempdir(), "missing.yaml")), "does not exist")
})

test_that("the country is not repeated in the campaign ID and title", {
  derive = function(siteName, countryCode) {
    data = dbData
    data$siteData$siteName = siteName
    birdscanR:::.derivedPackageMetadata(data, countryCode)[c("campaignID", "title")]
  }
  expect_identical(derive("LV_Pape", "lv"), list(
    campaignID = "LV_Pape_2024", title = "BirdScan MR1 radar data, Pape (LV), 2024"
  ))
  expect_identical(derive("Finland Helsinki", "FI"), list(
    campaignID = "FI_Helsinki_2024", title = "BirdScan MR1 radar data, Helsinki (FI), 2024"
  ))

  short = birdscanR:::.siteNameWithoutCountry
  expect_identical(short("NA_Namibia, Etosha", "NA"), "Etosha")
  expect_identical(short("United States of America - Ithaca", "US"), "Ithaca")
  # Only the given country, as a separate word, and never the whole name
  expect_identical(short("Finland Helsinki", "SE"), "Finland Helsinki")
  expect_identical(short("Finland Helsinki", NULL), "Finland Helsinki")
  expect_identical(short("De Haan", "DE"), "De Haan")
  expect_identical(short("Finlandia", "FI"), "Finlandia")
  expect_identical(short("Luxembourg", "LU"), "Luxembourg")
  expect_identical(short("Mexico City", "MX"), "Mexico City")
})

test_that("a year with only a few days is left out of the campaign ID", {
  label = function(...) birdscanR:::.campaignYearLabel(as.Date(c(...)))
  expect_identical(label("2024-03-01", "2024-11-01"), "2024")
  expect_identical(label("2024-08-01", "2025-01-03"), "2024")
  expect_identical(label("2024-12-30", "2025-06-01"), "2025")
  expect_identical(label("2024-08-01", "2025-01-08"), "2024-2025")
  expect_identical(label("2022-08-01", "2025-03-01"), "2022-2025")
  expect_identical(label("2024-12-26", "2025-01-02"), "2024")
})
