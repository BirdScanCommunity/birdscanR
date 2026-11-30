# Mocked Zenodo records for the citation rule:
# - packages 110..150 (version records 111..151); 110, 120 in owner collection
#   700, 130 and 140 in owner collections 710 and 720, 150 in none
# - packages 160, 170 in owner collections 730 and 740
# - owner collections 700..740 (version records 701..741) in community 900
citationRecord = function(id, concept, title, kind, isPartOf = character(0), creators = list(list(name = "Haest, Birgen"))) {
  list(
    id = id, doi = paste0("10.5072/zenodo.", id), conceptdoi = paste0("10.5072/zenodo.", concept),
    metadata = list(
      title = title, version = "1.0.0", publication_date = "2026-11-20", creators = creators,
      related_identifiers = lapply(isPartOf, function(x) list(identifier = x, relation = "isPartOf", scheme = "doi"))
    ),
    files = list(list(key = if (kind == "package") "datapackage.json" else "members.csv", links = list(self = "x")))
  )
}
citationRecords = function() {
  out = list()
  add = function(rec, concept) {
    out[[as.character(rec$id)]] <<- rec
    out[[as.character(concept)]] <<- rec
  }
  owners = c("110" = 700, "120" = 700, "130" = 710, "140" = 720, "150" = NA, "160" = 730, "170" = 740)
  for (p in names(owners)) {
    concept = as.integer(p)
    isPartOf = if (is.na(owners[[p]])) character(0) else c("https://github.com/x", paste0("10.5072/zenodo.", owners[[p]]))
    add(citationRecord(concept + 1L, concept, paste("Campaign", p), "package", isPartOf), concept)
  }
  for (o in c(700, 710, 720, 730, 740)) {
    add(citationRecord(o + 1L, o, paste("Owner collection", o), "collection", "10.5072/zenodo.900",
      creators = list(list(name = "Swiss Ornithological Institute"))
    ), o)
  }
  add(citationRecord(901, 900, "BirdScan MR1 community collection", "collection"), 900)
  out
}
mockCitationRecords = function() {
  records = citationRecords()
  mockRouter(newLog(), list(
    "GET /api/records/[0-9]+$" = function(req) {
      rec = records[[sub(".*/", "", req$url)]]
      if (is.null(rec)) httr2::response_json(status_code = 404, body = list(message = "Not found")) else rec
    }
  ))
}

test_that("citeDataPackages() cites up to 3 packages themselves", {
  skip_if_not_installed("httr2")
  httr2::local_mocked_responses(mockCitationRecords())
  refs = citeDataPackages(c("10.5072/zenodo.110", "10.5072/zenodo.120", "10.5072/zenodo.150"), sandbox = TRUE, token = "")
  expect_s3_class(refs, "mr1dpCitation")
  expect_identical(refs$level, rep("package", 3))
  expect_identical(refs$doi, c("10.5072/zenodo.111", "10.5072/zenodo.121", "10.5072/zenodo.151"))
  expect_identical(refs$text[1], "Haest B (2026) Campaign 110. Version 1.0.0. Zenodo. https://doi.org/10.5072/zenodo.111")
  expect_output(print(refs), "References for 3 MR1 data packages \\(cited as: package\\)")
})

test_that("citeDataPackages() cites owner collections for more than 3 packages", {
  skip_if_not_installed("httr2")
  httr2::local_mocked_responses(mockCitationRecords())
  ids = paste0("10.5072/zenodo.", c(110, 120, 130, 140, 150))
  expect_warning(
    refs <- citeDataPackages(ids, sandbox = TRUE, token = ""),
    "Not part of an owner collection, so cited themselves: 10.5072/zenodo.151"
  )
  expect_identical(refs$level, c(rep("owner collection", 3), "package"))
  expect_identical(refs$doi, c("10.5072/zenodo.701", "10.5072/zenodo.711", "10.5072/zenodo.721", "10.5072/zenodo.151"))
  expect_match(refs$text[1], "^Swiss Ornithological Institute \\(2026\\) Owner collection 700")
})

test_that("citeDataPackages() cites the community collection for more than 3 owner collections", {
  skip_if_not_installed("httr2")
  httr2::local_mocked_responses(mockCitationRecords())
  ids = paste0("10.5072/zenodo.", c(110, 130, 140, 160, 170))
  refs = citeDataPackages(ids, sandbox = TRUE, token = "")
  expect_identical(refs$level, "community collection")
  expect_identical(refs$doi, "10.5072/zenodo.901")
  bib = toBibtex(refs)
  expect_s3_class(bib, "Bibtex")
  expect_identical(bib[1], "@misc{zenodo_901,")
  expect_true("  author = {Haest, Birgen}," %in% bib)
  expect_true("  publisher = {Zenodo}," %in% bib)
})

test_that("citeDataPackages() takes data packages with their Zenodo information", {
  skip_if_not_installed("httr2")
  httr2::local_mocked_responses(mockCitationRecords())
  package = structure(list(campaignID = "A", "mr1dp:zenodo" = list(doi = "10.5072/zenodo.111", sandbox = TRUE)),
    class = c("mr1dp", "datapackage", "list")
  )
  merged = structure(list(campaignID = NULL, "mr1dp:campaigns" = list(
    B = list("mr1dp:zenodo" = list(doi = "10.5072/zenodo.121", sandbox = TRUE)),
    C = list(id = "https://doi.org/10.5072/zenodo.131")
  )), class = c("mr1dp", "datapackage", "list"))
  refs = citeDataPackages(list(package, merged), sandbox = TRUE, token = "")
  expect_identical(refs$doi, c("10.5072/zenodo.111", "10.5072/zenodo.121", "10.5072/zenodo.131"))

  unpublished = structure(list(campaignID = "D", bibliographicCitation = "Haest B (2026) D."),
    class = c("mr1dp", "datapackage", "list")
  )
  expect_error(citeDataPackages(unpublished), "has no Zenodo DOI.*Haest B \\(2026\\) D\\.")
  expect_error(citeDataPackages(list(1, 2)), "must be a data package")
})

test_that("references are built from the Zenodo metadata", {
  rec = citationRecord(5, 4, "A title", "package", creators = list(
    list(name = "Haest, Birgen"), list(name = "Schmid, Baptiste"), list(name = "Swiss Ornithological Institute")
  ))
  expect_identical(
    birdscanR:::.citationText(rec),
    "Haest B, Schmid B, Swiss Ornithological Institute (2026) A title. Version 1.0.0. Zenodo. https://doi.org/10.5072/zenodo.5"
  )
  expect_match(birdscanR:::.citationBibtex(rec), "author = \\{Haest, Birgen and Schmid, Baptiste and \\{Swiss Ornithological Institute\\}\\}")
})
