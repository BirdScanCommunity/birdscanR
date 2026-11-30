dbData = readRDS(system.file("extdata",
  "CH_Sempach_2024_SEP24_25_DataExtract.rds",
  package = "birdscanR"
))
template = system.file("extdata", "dataPackage", "metadataTemplate.yaml", package = "birdscanR")

formValues = function(...) {
  values = list(
    campaignID = "CH_Sempach_2024", title = " A title ", description = "A description", version = "1.0",
    id = "", keywords = "bird migration, radar,", ownerName = "Swiss Ornithological Institute", ownerRor = "",
    licence = "CC-BY-NC-4.0", embargo = "", bibliographicCitation = ""
  )
  utils::modifyList(values, list(...))
}
formContributor = function(...) {
  utils::modifyList(list(
    title = "Birgen Haest", givenName = "Birgen", familyName = "Haest", path = "0000-0002-8739-6460",
    email = "", organization = "Swiss Ornithological Institute", roles = c("ContactPerson", "DataCurator"),
    embargoRequestType = "1"
  ), list(...))
}

test_that(".metadataFormStart() starts from the file, the data or an empty form", {
  md = birdscanR:::.metadataFormStart(template, NULL, NULL)
  expect_identical(md$campaignID, "CH_Sempach_2024")

  missing = file.path(withr::local_tempdir(), "new.yaml")
  md = birdscanR:::.metadataFormStart(missing, dbData, "CH")
  expect_identical(md$campaignID, "CH_Sempach_2024")
  expect_identical(md$owner$name, "Swiss Ornithological Institute")
  expect_null(md$contributors)
  expect_identical(md$version, "1.0.0")
  expect_null(attr(md, "comments"))

  md = birdscanR:::.metadataFormStart(missing, NULL, NULL)
  expect_null(md$campaignID)
  expect_null(md$owner)
  expect_identical(md$licenses[[1]]$name, "CC-BY-4.0")
  expect_error(birdscanR:::.metadataFormStart(missing, dbData, "CHE"), "two-letter")
})

test_that(".formToMetadata() builds valid package metadata from the form", {
  base = yaml::read_yaml(template)
  md = birdscanR:::.formToMetadata(formValues(), list(formContributor()), base)
  expect_identical(md$title, "A title")
  expect_null(md$id)
  expect_null(md$embargo)
  expect_identical(md$keywords, list("bird migration", "radar"))
  expect_identical(md$owner, list(name = "Swiss Ornithological Institute"))
  expect_identical(md$licenses[[1]]$name, "CC-BY-NC-4.0")
  expect_identical(md$licenses[[1]]$path, "https://creativecommons.org/licenses/by-nc/4.0/")
  expect_identical(md$contributors[[1]]$path, "https://orcid.org/0000-0002-8739-6460")
  expect_identical(md$contributors[[1]]$embargoRequestType, 1L)
  expect_null(md$contributors[[1]]$email)
  expect_identical(md$relatedIdentifiers, base$relatedIdentifiers)
  expect_length(birdscanR:::.checkPackageMetadata(md), 0)

  # Missing values are reported by the checks
  md = birdscanR:::.formToMetadata(formValues(title = "  "), list(formContributor(roles = NULL)), base)
  expect_setequal(birdscanR:::.checkPackageMetadata(md), c(
    "'title' is required and must be a single, non-empty string.",
    "Contributor 1 (Birgen Haest): at least one role is required.",
    "At least one contributor must have the role 'ContactPerson'."
  ))
})

test_that(".writePackageMetadataYaml() keeps the layout of the template and round-trips", {
  base = yaml::read_yaml(template)
  md = birdscanR:::.formToMetadata(formValues(), list(formContributor(), formContributor(title = "B")), base)
  md$customField = "kept"
  file = withr::local_tempfile(fileext = ".yaml")
  birdscanR:::.writePackageMetadataYaml(md, file)
  lines = readLines(file)
  expect_true(any(grepl("^# Contributors \\(required", lines)))
  expect_true(any(grepl("editDataPackageMetadata", lines)))
  back = yaml::read_yaml(file)
  expect_identical(back$version, "1.0")
  expect_identical(back$customField, "kept")
  expect_length(back$contributors, 2)
  expect_length(suppressMessages(checkDataPackageMetadata(file)), 0)
  expect_identical(birdscanR:::.metadataFormStart(file, NULL, NULL)$title, "A title")
})

test_that("the form server shows the problems, manages contributors and saves", {
  skip_if_not_installed("shiny")
  file = file.path(withr::local_tempdir(), "metadata.yaml")
  md = birdscanR:::.metadataFormStart(file, dbData, "CH")
  shiny::testServer(birdscanR:::.metadataFormServer(md, file), {
    values = formValues()
    do.call(session$setInputs, values[names(values) != "title"])
    session$setInputs(title = md$title)
    expect_match(paste(as.character(output$status$html)), "Still to do \\(2\\).*'title' \\(full name\\) is required")

    session$setInputs(
      ctb_title_1 = "Birgen Haest", ctb_givenName_1 = "", ctb_familyName_1 = "", ctb_path_1 = "",
      ctb_email_1 = "", ctb_organization_1 = "", ctb_roles_1 = "ContactPerson", ctb_embargoRequestType_1 = "2"
    )
    expect_match(paste(as.character(output$status$html)), "metadata are valid")

    session$setInputs(addContributor = 1)
    expect_length(contributors(), 2)
    expect_identical(contributors()[[1]]$title, "Birgen Haest")
    session$setInputs(removeContributor = 2)
    expect_length(contributors(), 1)

    session$setInputs(save = 1)
    expect_true(file.exists(file))
    saved = yaml::read_yaml(file)
    expect_identical(saved$contributors[[1]]$embargoRequestType, 2L)
    expect_identical(saved$campaignID, "CH_Sempach_2024")
  })
})

test_that("editDataPackageMetadata() is only for interactive sessions", {
  skip_if(interactive())
  expect_error(editDataPackageMetadata(tempfile()), "interactive R session")
  expect_error(editDataPackageMetadata(1), "single character string")
})
