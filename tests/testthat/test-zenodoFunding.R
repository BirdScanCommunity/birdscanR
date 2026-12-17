dbData = readRDS(system.file("extdata",
  "CH_Sempach_2024_SEP24_25_DataExtract.rds",
  package = "birdscanR"
))
metadataList = yaml::read_yaml(system.file("extdata", "dataPackage", "metadataTemplate.yaml",
  package = "birdscanR"
))
snsf = "https://ror.org/00yjd3n13"
listedAward = list(funderName = "SNSF", funderIdentifier = snsf, awardNumber = 187775L)
customAward = list(
  funderName = "Example Foundation", awardNumber = "X-1", awardTitle = "A project",
  awardURI = "https://doi.org/10.1234/abc"
)

# Zenodo's lists of funders and awards, with one entry each
notFound = function(req) httr2::response_json(status_code = 404, body = list(message = "Not found"))
listRoutes = list(
  "GET /api/funders/00yjd3n13$" = function(req) list(id = "00yjd3n13", name = "Swiss National Science Foundation"),
  "GET /api/funders/" = notFound,
  "GET /api/awards/00yjd3n13%3A%3A187775$" = function(req) {
    list(id = "00yjd3n13::187775", number = "187775", title = list(en = "Listed project"))
  },
  "GET /api/awards/" = notFound
)

test_that("funding is checked", {
  check = birdscanR:::.checkFunding
  expect_length(check(NULL), 0)
  expect_length(check(list(listedAward, customAward, list(funderName = "Only a funder"))), 0)
  expect_match(check(listedAward), "must be a list of entries")
  expect_match(check(list(list(awardNumber = "1"))), "Funding 1: 'funderName' or 'funderIdentifier' is required")
  expect_match(check(list(list(funderIdentifier = "10.13039/501100001711"))), "must be a ROR URL")
  expect_match(check(list(list(funderName = "A", grant = "1"))), "unknown field\\(s\\) grant")
  expect_match(check(list(list(funderName = "A", awardNumber = "1", awardURI = "example.org"))), "'awardURI' must be a URL")
  expect_match(check(list(list(funderName = "A", awardURI = "https://example.org"))), "needs an 'awardNumber'")

  md = metadataList
  md$funding = list(list(awardNumber = "1"))
  expect_true(any(grepl("^Funding 1", birdscanR:::.checkPackageMetadata(md))))
})

test_that("createDataPackage() writes the funding, with award numbers as text", {
  md = metadataList
  md$funding = list(listedAward, customAward)
  outDir = withr::local_tempdir()
  createDataPackage(dbExtract = dbData, metadata = md, outputDirPath = outDir)
  packageDir = file.path(outDir, "CH_Sempach_2024")
  package = jsonlite::read_json(file.path(packageDir, "datapackage.json"))
  expect_identical(package$funding[[1]]$awardNumber, "187775")
  expect_identical(package$funding[[2]], customAward)
  expect_true(validateDataPackage(packageDir)$valid)
})

test_that(".zenodoFunding() links listed awards and adds others as given", {
  skip_if_not_installed("httr2")
  httr2::local_mocked_responses(mockRouter(newLog(), listRoutes))
  convert = function(...) birdscanR:::.zenodoFunding(list(...), base, "test-token")

  out = convert(listedAward, customAward, list(funderName = "Only a funder"))
  expect_identical(out$funding[[1]], list(funder = list(id = "00yjd3n13"), award = list(id = "00yjd3n13::187775")))
  expect_identical(out$funding[[2]], list(
    funder = list(name = "Example Foundation"),
    award = list(
      number = "X-1", title = list(en = "A project"),
      identifiers = list(list(scheme = "doi", identifier = "10.1234/abc"))
    )
  ))
  expect_identical(out$funding[[3]], list(funder = list(name = "Only a funder")))
  expect_match(out$labels[1], "Listed project")
  expect_match(out$labels[2], "not in Zenodo's list")

  # SNSF grant number with the prefix of the funding scheme
  out = convert(list(funderIdentifier = snsf, awardNumber = "310030_187775"))
  expect_identical(out$funding[[1]]$award, list(id = "00yjd3n13::187775"))

  # Listed funder, award not in the list
  out = convert(list(funderIdentifier = snsf, awardNumber = "999"))
  expect_identical(out$funding[[1]], list(funder = list(id = "00yjd3n13"), award = list(number = "999")))

  # Funder not in the list
  unknown = "https://ror.org/012345678"
  expect_warning(out <- convert(list(funderName = "B", funderIdentifier = unknown)), "added by name only")
  expect_identical(out$funding[[1]], list(funder = list(name = "B")))
  expect_error(convert(list(funderIdentifier = unknown)), "does not know the funder")

  # No funding: no requests
  httr2::local_mocked_responses(function(req) stop("No request expected."))
  expect_identical(birdscanR:::.zenodoFunding(NULL, base, "test-token"), list(funding = list(), labels = character(0)))
})

draftRecord = function(funding = NULL, errors = NULL) {
  list(
    id = "123", access = list(record = "public"), files = list(enabled = TRUE, count = 6),
    metadata = list(
      title = "A campaign", funding = funding,
      rights = list(list(id = "cc-by-4.0", icon = "cc-by-icon"))
    ),
    errors = errors
  )
}

test_that("uploadDataPackageToZenodo() adds the funding to the draft", {
  skip_if_not_installed("httr2")
  md = metadataList
  md$funding = list(listedAward, customAward)
  outDir = withr::local_tempdir()
  createDataPackage(dbExtract = dbData, metadata = md, outputDirPath = outDir)
  draft = list(
    id = 123, metadata = list(prereserve_doi = list(doi = "10.5281/zenodo.123")),
    links = list(bucket = paste0(base, "/api/files/bucket-1"), html = paste0(base, "/deposit/123"))
  )
  routes = c(listRoutes, list(
    "POST /api/deposit/depositions$" = function(req) draft,
    "PUT /api/files/bucket-1/" = function(req) list(key = "x"),
    "PUT /api/deposit/depositions/123$" = function(req) draft,
    "GET /api/records/123/draft$" = function(req) draftRecord(),
    "PUT /api/records/123/draft$" = function(req) draftRecord(funding = req$body$data$metadata$funding)
  ))
  log = newLog()
  httr2::local_mocked_responses(mockRouter(log, routes))
  expect_message(
    uploadDataPackageToZenodo(file.path(outDir, "CH_Sempach_2024"), token = "test-token", sandbox = TRUE, community = NULL),
    "Funding: Swiss National Science Foundation, 187775"
  )
  last = log$requests[[length(log$requests)]]
  expect_identical(requestSummary(log)[length(log$requests)], "PUT /api/records/123/draft")
  expect_length(last$body$metadata$funding, 2)
  expect_identical(last$body$metadata$title, "A campaign")
  expect_identical(last$body$metadata$rights, list(list(id = "cc-by-4.0")))

  # Zenodo saves invalid values, but reports them
  routes[["PUT /api/records/123/draft$"]] = function(req) {
    draftRecord(errors = list(list(field = "metadata.funding.0.funder", messages = list("Missing data."))))
  }
  httr2::local_mocked_responses(mockRouter(newLog(), routes))
  expect_error(
    suppressMessages(uploadDataPackageToZenodo(file.path(outDir, "CH_Sempach_2024"),
      token = "test-token", sandbox = TRUE, community = NULL, newVersion = FALSE
    )) |> suppressWarnings(),
    "did not accept the funding.*draft record 123"
  )
})

test_that("addZenodoRelatedIdentifiers() keeps the funding of the record", {
  skip_if_not_installed("httr2")
  custom = list(
    funder = list(name = "B"),
    award = list(number = "X-1", identifiers = list(list(scheme = "url", identifier = "https://example.org")))
  )
  funding = list(
    list(funder = list(id = "00yjd3n13", name = "SNSF"), award = list(id = "00yjd3n13::187775", number = "187775")),
    custom
  )
  log = newLog()
  httr2::local_mocked_responses(mockRouter(log, list(
    "GET /versions/latest$" = function(req) list(id = 101),
    "GET /api/deposit/depositions/101$" = function(req) {
      list(id = 101, submitted = TRUE, state = "done", metadata = list(title = "A", grants = list(list(id = "B::X-1"))))
    },
    "GET /api/records/101$" = function(req) draftRecord(funding = funding),
    "POST /actions/(edit|publish)$" = function(req) list(id = 101),
    "PUT /api/deposit/depositions/101$" = function(req) list(id = 101),
    "GET /api/records/101/draft$" = function(req) draftRecord(),
    "PUT /api/records/101/draft$" = function(req) draftRecord(funding = req$body$data$metadata$funding)
  )))
  suppressMessages(addZenodoRelatedIdentifiers(101,
    list(list(relationType = "IsPartOf", relatedIdentifier = "https://doi.org/10.5281/zenodo.900")),
    token = "test-token", sandbox = TRUE, publish = TRUE
  ))
  calls = requestSummary(log)
  legacy = log$requests[[which(calls == "PUT /api/deposit/depositions/101")]]
  expect_null(legacy$body$metadata$grants)
  restored = log$requests[[which(calls == "PUT /api/records/101/draft")]]
  expect_identical(restored$body$metadata$funding, list(
    list(funder = list(id = "00yjd3n13"), award = list(id = "00yjd3n13::187775")), custom
  ))
  expect_identical(calls[length(calls)], "POST /api/deposit/depositions/101/actions/publish")
})

test_that("the metadata form handles funding", {
  toMd = function(...) {
    birdscanR:::.formToMetadata(list(), list(), metadataList, list(...))$funding
  }
  blank = birdscanR:::.blankFunding()
  expect_null(toMd(blank))
  expect_identical(
    toMd(utils::modifyList(blank, list(funderIdentifier = " 00yjd3n13 ", awardNumber = "187775"))),
    list(list(funderIdentifier = snsf, awardNumber = "187775"))
  )

  # Award numbers stay text in the YAML file
  md = metadataList
  md$funding = list(customAward, list(funderName = "SNSF", awardNumber = "187775"))
  filePath = file.path(withr::local_tempdir(), "md.yaml")
  birdscanR:::.writePackageMetadataYaml(md, filePath)
  expect_identical(yaml::read_yaml(filePath)$funding, md$funding)

  skip_if_not_installed("shiny")
  shiny::testServer(birdscanR:::.metadataFormServer(md, filePath), {
    expect_length(funding(), 2)
    session$setInputs(addFunding = 1)
    expect_length(funding(), 3)
    session$setInputs(removeFunding = 1)
    expect_identical(metadata()$funding, md$funding[2])
  })
})

test_that("mergeDataPackages() combines the funding", {
  dayPackage = function(campaignID, day, funding) {
    md = metadataList
    md$campaignID = campaignID
    md$funding = funding
    createDataPackage(dbData, metadata = md, timeRangeTargetTZ = paste(day, c("00:00", "23:59")))
  }
  merged = mergeDataPackages(list(
    dayPackage("day1", "2024-09-24", list(customAward)),
    dayPackage("day2", "2024-09-25", list(customAward, list(funderName = "Other")))
  ))
  expect_identical(merged$funding, list(customAward, list(funderName = "Other")))
  expect_identical(merged[["mr1dp:campaigns"]]$day1$funding, list(customAward))
})

test_that("a new version keeps the funding of the previous version if the package has none", {
  skip_if_not_installed("httr2")
  previous = list(list(funder = list(name = "B"), award = list(number = "X-1")))
  upload = function(funding) {
    md = metadataList
    md$id = "https://doi.org/10.5281/zenodo.101"
    md$version = "1.0.1"
    md$funding = funding
    outDir = withr::local_tempdir()
    createDataPackage(dbExtract = dbData, metadata = md, outputDirPath = outDir)
    draft = list(
      id = 102,
      metadata = list(title = "old", grants = list(list(id = "B::X-1")), prereserve_doi = list(doi = "10.5281/zenodo.102")),
      links = list(bucket = paste0(base, "/api/files/bucket-102"), html = paste0(base, "/deposit/102"))
    )
    log = newLog()
    httr2::local_mocked_responses(mockRouter(log, list(
      "GET /versions/latest$" = function(req) list(id = 101),
      "GET /api/deposit/depositions/101$" = function(req) list(id = 101, submitted = TRUE, metadata = list(version = "1.0.0")),
      "GET /api/records/101$" = function(req) draftRecord(funding = previous),
      "POST /actions/newversion$" = function(req) {
        list(links = list(latest_draft = paste0(base, "/api/deposit/depositions/102")))
      },
      "GET /api/deposit/depositions/102$" = function(req) draft,
      "PUT /api/deposit/depositions/102$" = function(req) draft,
      "PUT /api/files/bucket-102/" = function(req) list(key = "x"),
      "GET /api/records/102/draft$" = function(req) draftRecord(),
      "PUT /api/records/102/draft$" = function(req) draftRecord(funding = req$body$data$metadata$funding)
    )))
    suppressMessages(uploadDataPackageToZenodo(file.path(outDir, "CH_Sempach_2024"),
      token = "test-token", sandbox = TRUE, community = NULL
    ))
    # The deposit API never gets awards
    for (r in log$requests[requestSummary(log) == "PUT /api/deposit/depositions/102"]) {
      expect_null(r$body$metadata$grants)
    }
    log$requests[[length(log$requests)]]$body$metadata$funding
  }
  expect_identical(upload(NULL), previous)
  expect_identical(upload(list(list(funderName = "New"))), list(list(funder = list(name = "New"))))
})
