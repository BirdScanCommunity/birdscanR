#' @title Fill In MR1 Data Package Metadata in a Form
#' @author Birgen Haest
#' @description [editDataPackageMetadata()] opens a form in the web browser to
#' fill in (or correct) the metadata of an MR1 data package, as an alternative
#' to editing the YAML file in a text editor. The form shows what is still
#' missing or wrong while you type (the same checks as
#' [checkDataPackageMetadata()]), and saves the metadata as YAML file, ready for
#' [createDataPackage()]. Metadata with problems can be saved too, to continue
#' later.
#'
#' The form runs on your own computer: nothing is sent over the internet. It
#' needs the package `shiny`; if it is not installed, you are asked whether to
#' install it.
#'
#' The form starts from:
#' - the metadata in `filePath`, if that file exists;
#' - otherwise, the values derived from `dbExtract` (see
#'   [createDataPackageMetadataTemplate()]), if given;
#' - otherwise, an empty form with the default licence, version and keywords.
#'
#' Related identifiers cannot be edited in the form; those in the file (or the
#' default link to birdscanR) are kept.
#' @param filePath Path of the YAML file with the metadata. If it exists, its
#' metadata are loaded into the form; saving overwrites it.
#' @param dbExtract optional. Named list with the database tables extracted by
#' [extractDbData()], used to fill in the form if `filePath` does not exist.
#' @param countryCode optional. Two-letter ISO country code of the site (e.g.
#' `"CH"`), used for the campaign ID together with `dbExtract`.
#' @param launch.browser logical. Open the form in the web browser (default),
#' or, if `FALSE`, only print its address. In RStudio, you can also use
#' `launch.browser = rstudioapi::viewer` to open it in the viewer pane.
#'
#' @return The path of the saved YAML file, invisibly, when the form is closed
#' with "Save and close"; `NULL` if it is closed without saving.
#' @family write file functions
#' @export
#' @examples
#' \dontrun{
#' # Fill in the metadata of a campaign in a form
#' # ===========================================================================
#' dbData = readRDS(system.file("extdata",
#'   "CH_Sempach_2024_SEP24_25_DataExtract.rds",
#'   package = "birdscanR"
#' ))
#' metadataFile = editDataPackageMetadata(
#'   filePath    = "CH_Sempach_2024_metadata.yaml",
#'   dbExtract   = dbData,
#'   countryCode = "CH"
#' )
#' }
editDataPackageMetadata = function(filePath, dbExtract = NULL, countryCode = NULL, launch.browser = TRUE) {
  if (!is.character(filePath) || length(filePath) != 1 || !nzchar(filePath)) {
    stop("'filePath' must be a single character string.")
  }
  if (!interactive()) {
    stop("editDataPackageMetadata() opens a form and can only be used in an interactive R session.")
  }
  .checkShiny()
  md = .metadataFormStart(filePath, dbExtract, countryCode)
  app = shiny::shinyApp(
    ui = .metadataFormUi(md, filePath),
    server = .metadataFormServer(md, filePath)
  )
  message("The form is open in your browser. Finish with 'Save and close' (or press Esc here to stop it).")
  invisible(shiny::runApp(app, launch.browser = launch.browser))
}

#' Check that shiny is installed, and offer to install it
#' @noRd
.checkShiny = function() {
  if (requireNamespace("shiny", quietly = TRUE)) {
    return(invisible(TRUE))
  }
  if (interactive() && isTRUE(utils::askYesNo("The form needs the package 'shiny'. Install it now?"))) {
    utils::install.packages("shiny")
  }
  if (!requireNamespace("shiny", quietly = TRUE)) {
    stop("The package 'shiny' is required for the form. Install it with install.packages(\"shiny\").")
  }
  invisible(TRUE)
}

# Licence titles shown in the form and written to the metadata
.mr1dpLicenseTitles = c(
  "CC-BY-4.0"    = "Creative Commons Attribution 4.0 International",
  "CC-BY-NC-4.0" = "Creative Commons Attribution Non Commercial 4.0 International"
)

#' Metadata the form starts from
#' @return named list with package metadata
#' @noRd
.metadataFormStart = function(filePath, dbExtract, countryCode) {
  if (file.exists(filePath)) {
    return(.readPackageMetadata(filePath))
  }
  md = yaml::read_yaml(system.file("extdata", "dataPackage", "metadataTemplate.yaml", package = "birdscanR"))
  # Leave out the example values of the template
  for (key in c("campaignID", "title", "description", "owner", "contributors")) md[key] = list(NULL)
  if (!is.null(dbExtract)) {
    if (!is.null(countryCode) && (!is.character(countryCode) || length(countryCode) != 1 ||
      !grepl("^[A-Za-z]{2}$", countryCode))) {
      stop("'countryCode' must be a two-letter ISO country code, e.g. 'CH', or NULL.")
    }
    if (!is.list(dbExtract) || !is.data.frame(dbExtract$siteData) || !is.data.frame(dbExtract$echoData)) {
      stop("'dbExtract' must be a list with the data frames 'siteData' and 'echoData', created by extractDbData().")
    }
    derived = .derivedPackageMetadata(dbExtract, countryCode)
    attr(derived, "comments") = NULL
    md[names(derived)] = derived
  }
  md
}

#' Empty contributor of the form
#' @noRd
.blankContributor = function() {
  list(
    title = "", givenName = "", familyName = "", path = "", email = "", organization = "",
    roles = list(), embargoRequestType = 1L
  )
}

#' Empty funding entry of the form
#' @noRd
.blankFunding = function() {
  list(funderName = "", funderIdentifier = "", awardNumber = "", awardTitle = "", awardURI = "")
}

#' Build package metadata from the values of the form
#' @param values named list with the main fields of the form (strings)
#' @param contributors list of contributors as in the form (strings, roles as
#' character vector)
#' @param base metadata the form started from (keeps fields not in the form)
#' @param funding list of funding entries as in the form (strings); entries
#' without any value are left out
#' @return named list with package metadata
#' @noRd
.formToMetadata = function(values, contributors, base, funding = base$funding) {
  clean = function(x) {
    x = trimws(paste(x %||% "", collapse = " "))
    if (nzchar(x)) x else NULL
  }
  orcidUrl = function(x) {
    x = clean(x)
    if (!is.null(x) && grepl("^\\d{4}-\\d{4}-\\d{4}-\\d{3}[0-9Xx]$", x)) x = paste0("https://orcid.org/", toupper(x))
    x
  }
  md = base
  for (key in c("campaignID", "title", "description", "version", "id", "embargo", "bibliographicCitation")) {
    md[key] = list(clean(values[[key]]))
  }
  ownerName = clean(values$ownerName)
  ownerRor = clean(values$ownerRor)
  md["owner"] = list(if (!is.null(ownerName) || !is.null(ownerRor)) Filter(Negate(is.null), list(name = ownerName, ror = ownerRor)))
  licence = clean(values$licence)
  md["licenses"] = list(if (!is.null(licence)) {
    list(Filter(Negate(is.null), list(
      name = licence, path = unname(.mr1dpLicenses[licence]), title = unname(.mr1dpLicenseTitles[licence])
    )))
  })
  keywords = trimws(strsplit(values$keywords %||% "", ",")[[1]])
  md["keywords"] = list(if (any(nzchar(keywords))) as.list(keywords[nzchar(keywords)]))
  md["contributors"] = list(if (length(contributors) > 0) {
    lapply(contributors, function(ctb) {
      out = list(
        title = clean(ctb$title), givenName = clean(ctb$givenName), familyName = clean(ctb$familyName),
        path = orcidUrl(ctb$path), email = clean(ctb$email), organization = clean(ctb$organization),
        roles = as.list(as.character(unlist(ctb$roles))),
        embargoRequestType = suppressWarnings(as.integer(ctb$embargoRequestType))
      )
      if (length(out$roles) == 0) out$roles = NULL
      if (length(out$embargoRequestType) == 0 || is.na(out$embargoRequestType)) out$embargoRequestType = NULL
      Filter(Negate(is.null), out)
    })
  })
  funding = lapply(funding, function(entry) {
    out = lapply(entry, clean)
    if (grepl("^(ror\\.org/)?0[a-z0-9]{6}[0-9]{2}$", out$funderIdentifier %||% "")) {
      out$funderIdentifier = paste0("https://ror.org/", sub("^ror\\.org/", "", out$funderIdentifier))
    }
    Filter(Negate(is.null), out)
  })
  funding = Filter(length, funding)
  md["funding"] = list(if (length(funding) > 0) funding)
  md
}

#' Write package metadata to a YAML file in the layout of the template
#' @description Keeps the explanations (comments) of the template. Fields that
#' are not in the template are added at the end.
#' @noRd
.writePackageMetadataYaml = function(md, filePath) {
  lines = readLines(system.file("extdata", "dataPackage", "metadataTemplate.yaml", package = "birdscanR"),
    encoding = "UTF-8"
  )
  lines = sub(
    "^# The values below are an example for the Sempach test dataset; replace them\\.$",
    "# Written by birdscanR::editDataPackageMetadata(); you can also edit it here.",
    lines
  )
  keys = sub(":.*$", "", grep("^[A-Za-z]+:", lines, value = TRUE))
  for (key in keys) {
    lines = .setYamlValue(lines, key, md[[key]])
  }
  extra = setdiff(names(md), keys)
  extra = extra[!vapply(md[extra], is.null, logical(1))]
  if (length(extra) > 0) {
    lines = c(lines, "", "# Other fields", strsplit(yaml::as.yaml(md[extra]), "\n")[[1]])
  }
  writeLines(enc2utf8(lines), filePath, useBytes = TRUE)
  invisible(filePath)
}

#' User interface of the metadata form
#' @noRd
.metadataFormUi = function(md, filePath) {
  textField = function(id, label, value, placeholder = NULL, required = FALSE, yamlName = id) {
    shiny::textInput(id, .formLabel(label, yamlName, required), value = value %||% "", width = "100%", placeholder = placeholder)
  }
  licence = md$licenses[[1]]$name %||% "CC-BY-4.0"
  shiny::fluidPage(
    title = "MR1 data package metadata",
    shiny::tags$head(shiny::tags$style(shiny::HTML(paste(
      "body { max-width: 1200px; margin: auto; }",
      ".mr1-yaml { color: #888; font-weight: normal; font-size: 0.85em; }",
      ".mr1-req { color: #c0392b; }",
      ".mr1-contributor { border: 1px solid #ddd; border-radius: 6px; padding: 10px 14px; margin-bottom: 12px; }",
      ".mr1-status { position: sticky; top: 10px; }",
      ".mr1-ok { color: #1e7b34; font-weight: bold; }",
      ".mr1-problems li { color: #c0392b; margin-bottom: 4px; }",
      "h3 { margin-top: 24px; }"
    )))),
    shiny::h2("MR1 data package metadata"),
    shiny::p(
      "Fill in the description of the campaign. Fields marked ", shiny::span("*", class = "mr1-req"),
      " are required. The file is saved as: ", shiny::code(normalizePath(filePath, mustWork = FALSE))
    ),
    shiny::fluidRow(
      shiny::column(
        8,
        shiny::h3("Campaign"),
        textField("campaignID", "Campaign ID", md$campaignID, "<country code>_<site>_<year>, e.g. CH_Sempach_2024", TRUE),
        textField("title", "Title", md$title, required = TRUE),
        shiny::textAreaInput("description", .formLabel("Description", "description", TRUE),
          value = md$description %||% "", width = "100%", rows = 4
        ),
        shiny::fluidRow(
          shiny::column(4, textField("version", "Version", md$version, "1.0.0", TRUE)),
          shiny::column(8, textField("id", "DOI on Zenodo", md$id, "Empty for the first upload; e.g. https://doi.org/10.5281/zenodo.1234567"))
        ),
        textField("keywords", "Keywords (separated by commas)", paste(unlist(md$keywords), collapse = ", "), yamlName = "keywords"),
        shiny::h3("Owner, licence and embargo"),
        shiny::fluidRow(
          shiny::column(7, textField("ownerName", "Owner (organisation)", md$owner$name, required = TRUE, yamlName = "owner")),
          shiny::column(5, textField("ownerRor", "ROR of the owner (optional)", md$owner$ror, "https://ror.org/...", yamlName = "owner"))
        ),
        shiny::fluidRow(
          shiny::column(7, shiny::selectInput("licence", .formLabel("Licence", "licenses", TRUE),
            choices = stats::setNames(names(.mr1dpLicenses), paste0(names(.mr1dpLicenses), " (", .mr1dpLicenseTitles, ")")),
            selected = licence, width = "100%"
          )),
          shiny::column(5, textField("embargo", "End of the embargo", md$embargo, "YYYY-MM-DD; empty: 5 years after the data"))
        ),
        shiny::h3("Contributors"),
        shiny::p(
          "Everyone who should get credit for the dataset. At least one contributor must be the ContactPerson.",
          "Give the ORCID whenever possible."
        ),
        shiny::uiOutput("contributors"),
        shiny::actionButton("addContributor", "Add contributor", icon = shiny::icon("user-plus")),
        shiny::h3("Funding"),
        shiny::p(
          "Funders and awards (grants) that paid for the campaign or the dataset (optional).",
          "With the ROR of the funder (see ror.org) and the award number, Zenodo can link the award to its own list."
        ),
        shiny::uiOutput("funding"),
        shiny::actionButton("addFunding", "Add funding", icon = shiny::icon("plus")),
        shiny::h3("Citation"),
        textField(
          "bibliographicCitation", "Suggested citation (optional)", md$bibliographicCitation,
          "Empty: built from the contributors, year and title"
        ),
        shiny::br(), shiny::br()
      ),
      shiny::column(
        4,
        class = "mr1-status",
        shiny::div(
          class = "well",
          shiny::h4("Status"),
          shiny::uiOutput("status"),
          shiny::hr(),
          shiny::actionButton("save", "Save", icon = shiny::icon("floppy-disk")),
          shiny::actionButton("saveClose", "Save and close", class = "btn-primary", icon = shiny::icon("check")),
          shiny::actionButton("cancel", "Close without saving"),
          shiny::p(shiny::br(), shiny::textOutput("saved"))
        )
      )
    )
  )
}

#' Label of a form field with its name in the YAML file
#' @noRd
.formLabel = function(label, yamlName, required = FALSE) {
  shiny::tagList(label, if (required) shiny::span("*", class = "mr1-req"), shiny::span(paste0(" (", yamlName, ")"), class = "mr1-yaml"))
}

#' Form fields of one contributor
#' @noRd
.contributorUi = function(i, ctb) {
  id = function(field) paste0("ctb_", field, "_", i)
  half = function(...) shiny::column(6, ...)
  shiny::div(
    class = "mr1-contributor",
    shiny::fluidRow(
      shiny::column(10, shiny::h4(paste("Contributor", i))),
      shiny::column(2, shiny::tags$button(
        type = "button", class = "btn btn-link", "Remove",
        onclick = sprintf("Shiny.setInputValue('removeContributor', %d, {priority: 'event'})", i)
      ))
    ),
    shiny::fluidRow(
      half(shiny::textInput(id("title"), .formLabel("Full name", "title", TRUE), ctb$title %||% "", width = "100%")),
      half(shiny::textInput(id("path"), .formLabel("ORCID", "path"), ctb$path %||% "",
        width = "100%",
        placeholder = "0000-0000-0000-0000"
      ))
    ),
    shiny::fluidRow(
      half(shiny::textInput(id("givenName"), .formLabel("Given name", "givenName"), ctb$givenName %||% "", width = "100%")),
      half(shiny::textInput(id("familyName"), .formLabel("Family name", "familyName"), ctb$familyName %||% "", width = "100%"))
    ),
    shiny::fluidRow(
      half(shiny::textInput(id("organization"), .formLabel("Affiliation", "organization"), ctb$organization %||% "", width = "100%")),
      half(shiny::textInput(id("email"), .formLabel("E-mail (optional)", "email"), ctb$email %||% "", width = "100%"))
    ),
    shiny::fluidRow(
      half(shiny::selectizeInput(id("roles"), .formLabel("Roles", "roles", TRUE),
        choices = .mr1dpRoles, selected = unlist(ctb$roles), multiple = TRUE, width = "100%"
      )),
      half(shiny::radioButtons(id("embargoRequestType"), .formLabel("Data requests during the embargo", "embargoRequestType", TRUE),
        choices = c("Contact me (potential collaborator)" = 1, "Citation only" = 2),
        selected = ctb$embargoRequestType %||% 1
      ))
    )
  )
}

#' Form fields of one funding entry
#' @noRd
.fundingUi = function(i, entry) {
  field = function(width, name, label, placeholder = NULL) {
    shiny::column(width, shiny::textInput(paste0("fnd_", name, "_", i), .formLabel(label, name),
      as.character(entry[[name]] %||% ""),
      width = "100%", placeholder = placeholder
    ))
  }
  shiny::div(
    class = "mr1-contributor",
    shiny::fluidRow(
      shiny::column(10, shiny::h4(paste("Funding", i))),
      shiny::column(2, shiny::tags$button(
        type = "button", class = "btn btn-link", "Remove",
        onclick = sprintf("Shiny.setInputValue('removeFunding', %d, {priority: 'event'})", i)
      ))
    ),
    shiny::fluidRow(
      field(6, "funderName", "Funder"),
      field(6, "funderIdentifier", "ROR of the funder", "https://ror.org/...")
    ),
    shiny::fluidRow(
      field(4, "awardNumber", "Award number"),
      field(8, "awardTitle", "Award title")
    ),
    shiny::fluidRow(field(12, "awardURI", "Web page or DOI of the award", "https://..."))
  )
}

#' Server of the metadata form
#' @noRd
.metadataFormServer = function(md, filePath) {
  ctbFields = c("title", "givenName", "familyName", "path", "email", "organization", "roles", "embargoRequestType")
  mainFields = c(
    "campaignID", "title", "description", "version", "id", "keywords", "ownerName", "ownerRor",
    "licence", "embargo", "bibliographicCitation"
  )
  function(input, output, session) {
    startContributors = lapply(md$contributors %||% list(), function(ctb) utils::modifyList(.blankContributor(), ctb))
    if (length(startContributors) == 0) startContributors = list(.blankContributor())
    contributors = shiny::reactiveVal(startContributors)

    # Contributors as currently filled in
    currentContributors = function() {
      stored = contributors()
      lapply(seq_along(stored), function(i) {
        # Not yet shown in the browser: use the stored values
        if (is.null(input[[paste0("ctb_title_", i)]])) {
          return(stored[[i]])
        }
        ctb = stats::setNames(lapply(ctbFields, function(field) input[[paste0("ctb_", field, "_", i)]]), ctbFields)
        if (is.null(ctb$roles)) ctb$roles = list()
        ctb
      })
    }

    output$contributors = shiny::renderUI({
      shiny::tagList(lapply(seq_along(contributors()), function(i) .contributorUi(i, contributors()[[i]])))
    })
    shiny::observeEvent(input$addContributor, {
      contributors(c(currentContributors(), list(.blankContributor())))
    })
    shiny::observeEvent(input$removeContributor, {
      contributors(currentContributors()[-input$removeContributor])
    })

    funding = shiny::reactiveVal(lapply(.cleanFunding(md$funding), function(entry) {
      utils::modifyList(.blankFunding(), entry)
    }) %||% list())

    # Funding as currently filled in
    currentFunding = function() {
      stored = funding()
      lapply(seq_along(stored), function(i) {
        # Not yet shown in the browser: use the stored values
        if (is.null(input[[paste0("fnd_funderName_", i)]])) {
          return(stored[[i]])
        }
        fields = names(.blankFunding())
        stats::setNames(lapply(fields, function(field) input[[paste0("fnd_", field, "_", i)]]), fields)
      })
    }

    output$funding = shiny::renderUI({
      shiny::tagList(lapply(seq_along(funding()), function(i) .fundingUi(i, funding()[[i]])))
    })
    shiny::observeEvent(input$addFunding, {
      funding(c(currentFunding(), list(.blankFunding())))
    })
    shiny::observeEvent(input$removeFunding, {
      funding(currentFunding()[-input$removeFunding])
    })

    metadata = shiny::reactive({
      values = stats::setNames(lapply(mainFields, function(f) input[[f]]), mainFields)
      .formToMetadata(values, currentContributors(), md, currentFunding())
    })

    output$status = shiny::renderUI({
      problems = .checkPackageMetadata(metadata())
      if (length(problems) == 0) {
        shiny::p(class = "mr1-ok", "Complete: the metadata are valid.")
      } else {
        shiny::tagList(
          shiny::p(paste0("Still to do (", length(problems), "):")),
          shiny::tags$ul(class = "mr1-problems", lapply(problems, shiny::tags$li))
        )
      }
    })

    save = function() {
      .writePackageMetadataYaml(metadata(), filePath)
      problems = .checkPackageMetadata(metadata())
      output$saved = shiny::renderText(paste0(
        "Saved at ", format(Sys.time(), "%H:%M:%S"),
        if (length(problems) > 0) paste0(" (", length(problems), " problem(s) left)")
      ))
    }
    shiny::observeEvent(input$save, save())
    # The form keeps running when the browser tab is closed or reloaded, so
    # that nothing is lost on a reload; it ends with these buttons (or Esc in R)
    shiny::observeEvent(input$saveClose, {
      save()
      shiny::stopApp(filePath)
    })
    shiny::observeEvent(input$cancel, shiny::stopApp(NULL))
  }
}
