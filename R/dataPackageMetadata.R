#' @title Create MR1 Data Package Metadata Template
#' @author Birgen Haest
#' @description [createDataPackageMetadataTemplate()] writes a commented YAML
#' template with the package-level metadata of an MR1 data package: campaign ID,
#' title, description, version, owner, licence, embargo, keywords, contributors
#' (with ORCID, affiliation, DataCite roles and embargo request type), funding
#' (funders and awards), related identifiers and suggested citation. Fill in the template and pass its path to
#' the `metadata` argument of [createDataPackage()], and check it first with
#' [checkDataPackageMetadata()]. To fill in the metadata in a form instead of
#' a text editor, use [editDataPackageMetadata()].
#'
#' Without `dbExtract`, the template contains example values for the Sempach
#' test dataset. With `dbExtract`, the values that can be derived from the data
#' are filled in: campaign ID (`<countryCode>_<site name>_<year(s)>`), title
#' and description (site name and the period of the echo data) and owner (the
#' customer of the site). A country code or country name at the start of the
#' site name is left out of the campaign ID and title if it is that of
#' `countryCode` (e.g. `LV_Pape` gives `LV_Pape_2025`), and so is a year with at
#' most 7 days of the period, e.g. for a campaign that ends in the first days of
#' January. The example contributor is removed, so the contributors must be
#' filled in before the metadata pass the checks.
#' @param filePath Path of the YAML file to write.
#' @param dbExtract optional. Named list with the database tables extracted by
#' [extractDbData()] (at least `siteData` and `echoData`), used to fill in the
#' template.
#' @param countryCode optional. Two-letter ISO country code of the site (e.g.
#' `"CH"`), used for the campaign ID. Without it, the campaign ID is left empty
#' (with a suggestion in a comment).
#' @param overwrite logical. If `TRUE`, an existing file is overwritten. Default
#' is `FALSE`.
#'
#' @return The path of the written file, invisibly.
#' @family write file functions
#' @export
#' @examples
#' # Write the metadata template
#' # ===========================================================================
#' metadataFile = file.path(tempdir(), "CH_Sempach_2024_metadata.yaml")
#' createDataPackageMetadataTemplate(filePath = metadataFile, overwrite = TRUE)
#'
#' # Write a template filled in from the data
#' # ===========================================================================
#' dbData = readRDS(system.file("extdata",
#'   "CH_Sempach_2024_SEP24_25_DataExtract.rds",
#'   package = "birdscanR"
#' ))
#' createDataPackageMetadataTemplate(
#'   filePath    = metadataFile,
#'   dbExtract   = dbData,
#'   countryCode = "CH",
#'   overwrite   = TRUE
#' )
#' # Fill in the contributors, then check the file
#' checkDataPackageMetadata(metadataFile)
createDataPackageMetadataTemplate = function(filePath, dbExtract = NULL, countryCode = NULL, overwrite = FALSE) {
  if (!is.character(filePath) || length(filePath) != 1) {
    stop("'filePath' must be a single character string.")
  }
  if (file.exists(filePath) && !isTRUE(overwrite)) {
    stop(paste0("'filePath' already exists: ", filePath, ". Use 'overwrite = TRUE' to replace it."))
  }
  if (!is.null(countryCode) && (!is.character(countryCode) || length(countryCode) != 1 ||
    !grepl("^[A-Za-z]{2}$", countryCode))) {
    stop("'countryCode' must be a two-letter ISO country code, e.g. 'CH', or NULL.")
  }
  templatePath = system.file("extdata", "dataPackage", "metadataTemplate.yaml",
    package = "birdscanR"
  )
  if (is.null(dbExtract)) {
    file.copy(templatePath, filePath, overwrite = TRUE)
    return(invisible(filePath))
  }
  if (!is.list(dbExtract) || !is.data.frame(dbExtract$siteData) || !is.data.frame(dbExtract$echoData)) {
    stop("'dbExtract' must be a list with the data frames 'siteData' and 'echoData', created by extractDbData().")
  }
  lines = readLines(templatePath, encoding = "UTF-8")
  lines = sub(
    "^# The values below are an example for the Sempach test dataset; replace them\\.$",
    "# Values derived from the data are filled in; check them and fill in the rest.",
    lines
  )
  values = .derivedPackageMetadata(dbExtract, countryCode)
  comments = attr(values, "comments")
  for (key in names(values)) {
    lines = .setYamlValue(lines, key, values[[key]], comments[[key]])
  }
  writeLines(enc2utf8(lines), filePath, useBytes = TRUE)
  if (is.null(values$campaignID)) {
    message("Fill in 'campaignID' (no 'countryCode' given) and the contributors in ", filePath, ".")
  } else {
    message("Fill in the contributors in ", filePath, " and check the other values.")
  }
  invisible(filePath)
}

#' Check MR1 Data Package or Collection Metadata
#' @author Birgen Haest
#' @description [checkDataPackageMetadata()] checks a metadata file (or list)
#' before it is used, and lists all problems at once: the metadata of a data
#' package (see [createDataPackageMetadataTemplate()] and [createDataPackage()])
#' or, if it has a `collectionID`, of a collection (see
#' [createCollectionMetadataTemplate()] and [uploadCollectionToZenodo()]).
#' These are the same checks that [createDataPackage()] and
#' [uploadCollectionToZenodo()] run before they start.
#' @param metadata path to a YAML file, or a named list with the same structure.
#'
#' @return A character vector with the problems found (empty if none),
#' invisibly. The problems are also shown as message.
#' @family write file functions
#' @export
#' @examples
#' # Check the example metadata template
#' # ===========================================================================
#' checkDataPackageMetadata(system.file("extdata", "dataPackage", "metadataTemplate.yaml",
#'   package = "birdscanR"
#' ))
checkDataPackageMetadata = function(metadata) {
  md = .readPackageMetadata(metadata)
  isCollection = !is.null(md$collectionID)
  problems = if (isCollection) .checkCollectionMetadata(md) else .checkPackageMetadata(md)
  what = if (isCollection) "collection" else "data package"
  if (length(problems) == 0) {
    message("The ", what, " metadata are valid.")
  } else {
    message(
      "The ", what, " metadata are not valid:\n",
      paste0("- ", problems, collapse = "\n")
    )
  }
  invisible(problems)
}

#' Package metadata that can be derived from a database extract
#' @param dbExtract list with siteData and echoData
#' @param countryCode two-letter country code or NULL
#' @return named list of values for the template (NULL: leave empty)
#' @noRd
.derivedPackageMetadata = function(dbExtract, countryCode) {
  site = dbExtract$siteData[1, , drop = FALSE]
  siteName = if (!is.null(site$siteName) && !is.na(site$siteName)) as.character(site$siteName) else "Unknown site"
  shortName = .siteNameWithoutCountry(siteName, countryCode)
  siteCode = gsub("[^A-Za-z0-9]", "", iconv(shortName, to = "ASCII//TRANSLIT", sub = ""))
  timeColumn = if ("time_stamp_targetTZ" %in% names(dbExtract$echoData)) "time_stamp_targetTZ" else NULL
  if (is.null(timeColumn) || nrow(dbExtract$echoData) == 0) {
    stop("'dbExtract$echoData' must contain echoes with 'time_stamp_targetTZ'.")
  }
  timeRange = range(dbExtract$echoData[[timeColumn]], na.rm = TRUE)
  tz = attr(dbExtract$echoData[[timeColumn]], "tzone") %||% ""
  days = format(timeRange, "%Y-%m-%d", tz = tz)
  yearLabel = .campaignYearLabel(as.Date(days))
  place = paste0(shortName, if (!is.null(countryCode)) paste0(" (", toupper(countryCode), ")"))
  siteDesc = if (!is.null(site$siteDesc) && !is.na(site$siteDesc) && site$siteDesc != siteName) paste0(" (", site$siteDesc, ")") else ""
  customer = if (!is.null(site$customer) && !is.na(site$customer) && nzchar(site$customer)) as.character(site$customer) else NULL

  out = list(
    campaignID = if (!is.null(countryCode)) paste(toupper(countryCode), siteCode, yearLabel, sep = "_"),
    title = paste0("BirdScan MR1 radar data, ", place, ", ", yearLabel),
    description = paste0(
      "Echo data recorded with a BirdScan MR1 vertical-looking radar at ", siteName, siteDesc,
      " from ", days[1], " to ", days[2], ", with measurement protocols, blind times, ",
      "sunrise/sunset times and radar/site parameters. Created with the R package birdscanR."
    ),
    contributors = NULL
  )
  if (!is.null(customer)) {
    out$owner = list(name = customer)
    # Keep the ROR of the template owner if it is the same organisation
    if (identical(customer, "Swiss Ornithological Institute")) out$owner$ror = "https://ror.org/03mcsbr76"
  }
  attr(out, "comments") = list(
    campaignID = if (is.null(countryCode)) paste0("# e.g. XX_", siteCode, "_", yearLabel, " (XX: country code)"),
    contributors = c(
      "  # - title: Full Name",
      "  #   givenName: Given",
      "  #   familyName: Family",
      "  #   path: https://orcid.org/0000-0000-0000-0000",
      "  #   organization: Affiliation",
      "  #   roles: [ContactPerson]",
      "  #   embargoRequestType: 1"
    )
  )
  out
}

#' Remove the country from the start of a site name
#' @description Removes the country code (upper case) or the English country
#' name, followed by a space, underscore, hyphen, comma or colon, e.g.
#' "LV_Pape" or "Finland Helsinki". Names like "Mexico City" are kept.
#' @param siteName site name
#' @param countryCode two-letter country code, or NULL (name returned as is)
#' @return site name
#' @noRd
.siteNameWithoutCountry = function(siteName, countryCode) {
  if (is.null(countryCode)) {
    return(siteName)
  }
  countryCode = toupper(countryCode)
  # na.strings: "NA" is the code of Namibia
  countries = utils::read.csv(
    system.file("extdata", "dataPackage", "countryNames.csv", package = "birdscanR"),
    na.strings = character(0)
  )
  countryNames = countries$name[countries$countryCode == countryCode]
  countryNames = countryNames[order(nchar(countryNames), decreasing = TRUE)]
  separator = "[ _,:-]+"
  shortName = sub(paste0("^", countryCode, separator), "", siteName)
  if (length(countryNames) > 0) {
    shortName = sub(paste0("^(", paste(countryNames, collapse = "|"), ")", separator), "", shortName, ignore.case = TRUE)
  }
  if (!grepl("[[:alnum:]]", shortName) || tolower(shortName) == "city") siteName else shortName
}

#' Year(s) of a campaign, for the campaign ID and title
#' @description Years with at most `minDays` days of the period are left out,
#' unless that holds for all years: then the year with most days is used.
#' @param days first and last date of the period
#' @param minDays number of days
#' @return e.g. "2024" or "2024-2025"
#' @noRd
.campaignYearLabel = function(days, minDays = 7) {
  daysPerYear = table(format(seq(days[1], days[2], by = "day"), "%Y"))
  years = names(daysPerYear)[daysPerYear > minDays]
  if (length(years) == 0) years = names(daysPerYear)[which.max(daysPerYear)]
  paste(unique(range(years)), collapse = "-")
}

#' Replace the value of a top-level key in the lines of a YAML file
#' @description The key line and its indented lines are replaced; comment
#' lines above the key are kept.
#' @param lines character vector with the lines of the YAML file
#' @param key top-level key
#' @param value new value; NULL leaves the key empty
#' @param comments optional lines added after the key
#' @return character vector
#' @noRd
.setYamlValue = function(lines, key, value, comments = NULL) {
  start = grep(paste0("^", key, ":"), lines)
  if (length(start) != 1) stop(paste0("Key '", key, "' not found once in the template."))
  end = start
  while (end < length(lines) && grepl("^[ \t]+\\S", lines[end + 1])) end = end + 1
  new = if (is.null(value)) {
    paste0(key, ":")
  } else {
    sub("\n$", "", strsplit(yaml::as.yaml(stats::setNames(list(value), key), line.sep = "\n"), "\n")[[1]])
  }
  c(lines[seq_len(start - 1)], new, comments, lines[-seq_len(end)])
}

# Allowed values for package-level metadata
# ==============================================================================
.mr1dpRoles = c(
  "ContactPerson", "ProjectLeader", "DataCollector", "DataCurator",
  "Researcher", "RightsHolder", "Supervisor"
)
.mr1dpLicenses = c(
  "CC-BY-4.0"    = "https://creativecommons.org/licenses/by/4.0/",
  "CC-BY-NC-4.0" = "https://creativecommons.org/licenses/by-nc/4.0/"
)
.mr1dpDefaultEmbargoYears = 5

#' Read MR1 data package metadata from a YAML file or a list
#' @param metadata path to a YAML file, or a named list with the same structure.
#' @return named list
#' @noRd
.readPackageMetadata = function(metadata) {
  if (is.character(metadata) && length(metadata) == 1) {
    if (!file.exists(metadata)) {
      stop(paste0("The metadata file does not exist: ", metadata))
    }
    md = yaml::read_yaml(metadata)
  } else if (is.list(metadata)) {
    md = metadata
  } else {
    stop("'metadata' must be the path to a YAML file or a named list. See createDataPackageMetadataTemplate().")
  }
  if (is.null(names(md)) || any(names(md) == "")) {
    stop("'metadata' must be a named list.")
  }
  return(md)
}

#' Check whether an ORCID has a valid format and checksum (ISO 7064 11,2)
#' @param orcid ORCID, either bare (0000-0000-0000-0000) or as URL
#' @return logical
#' @noRd
.isValidOrcid = function(orcid) {
  id = sub("^https?://orcid.org/", "", orcid)
  if (!grepl("^\\d{4}-\\d{4}-\\d{4}-\\d{3}[0-9X]$", id)) {
    return(FALSE)
  }
  digits = strsplit(gsub("-", "", id), "")[[1]]
  total = 0
  for (d in digits[1:15]) {
    total = (total + as.integer(d)) * 2
  }
  check = (12 - (total %% 11)) %% 11
  check = ifelse(check == 10, "X", as.character(check))
  return(check == digits[16])
}

#' Check MR1 data package metadata
#' @description Returns the problems found instead of stopping, so that the
#' same checks can be reused by a data package validator.
#' @param md named list with package metadata, see `.readPackageMetadata()`.
#' @return character vector with problems; empty if none
#' @noRd
.checkPackageMetadata = function(md) {
  problems = character(0)
  isString = function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)

  # Required single strings
  # ============================================================================
  for (field in c("campaignID", "title", "description", "version")) {
    if (!isString(md[[field]])) {
      problems = c(problems, paste0("'", field, "' is required and must be a single, non-empty string."))
    }
  }
  if (isString(md$campaignID) && !grepl("^[A-Za-z0-9._-]+$", md$campaignID)) {
    problems = c(problems, "'campaignID' may only contain letters, digits, '.', '-' and '_'.")
  }

  # Owner
  # ============================================================================
  if (!is.list(md$owner) || !isString(md$owner$name)) {
    problems = c(problems, "'owner' is required and must have a 'name'.")
  }

  # Embargo
  # ============================================================================
  if (!is.null(md$embargo)) {
    embargoDate = tryCatch(as.Date(md$embargo), error = function(e) NA)
    if (length(embargoDate) != 1 || is.na(embargoDate)) {
      problems = c(problems, "'embargo' must be a date formatted as YYYY-MM-DD, or empty.")
    }
  }

  # Licence, contributors, funding and related identifiers
  # ============================================================================
  problems = c(problems, .checkSharedMetadata(md))

  return(unique(problems))
}

#' Check the licence, contributors, funding and related identifiers of metadata
#' @description Shared by the metadata checks of data packages and collections.
#' @param md named list with metadata
#' @param embargoRequestType logical. Must each contributor have an
#' `embargoRequestType`?
#' @return character vector with problems; empty if none
#' @noRd
.checkSharedMetadata = function(md, embargoRequestType = TRUE) {
  problems = character(0)
  isString = function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)

  # Licence
  # ============================================================================
  if (!is.list(md$licenses) || length(md$licenses) == 0) {
    problems = c(problems, "'licenses' is required and must contain at least one licence.")
  } else {
    for (lic in md$licenses) {
      if (!is.list(lic) || !isString(lic$name) || !lic$name %in% names(.mr1dpLicenses)) {
        problems = c(problems, paste0(
          "Each licence must have a 'name' out of: ",
          paste(names(.mr1dpLicenses), collapse = ", "), "."
        ))
      }
    }
  }

  # Contributors
  # ============================================================================
  if (!is.list(md$contributors) || length(md$contributors) == 0) {
    problems = c(problems, "'contributors' is required and must contain at least one contributor.")
  } else {
    allRoles = character(0)
    for (i in seq_along(md$contributors)) {
      ctb = md$contributors[[i]]
      label = paste0("Contributor ", i, if (is.list(ctb) && isString(ctb$title)) paste0(" (", ctb$title, ")"))
      if (!is.list(ctb) || !isString(ctb$title)) {
        problems = c(problems, paste0(label, ": 'title' (full name) is required."))
        next
      }
      roles = unlist(ctb$roles)
      if (length(roles) == 0) {
        problems = c(problems, paste0(label, ": at least one role is required."))
      } else if (!all(roles %in% .mr1dpRoles)) {
        problems = c(problems, paste0(
          label, ": invalid role(s) ",
          paste(setdiff(roles, .mr1dpRoles), collapse = ", "),
          ". Allowed: ", paste(.mr1dpRoles, collapse = ", "), "."
        ))
      }
      allRoles = c(allRoles, roles)
      if (!is.null(ctb$path) && !.isValidOrcid(ctb$path)) {
        problems = c(problems, paste0(label, ": 'path' must be a valid ORCID URL (https://orcid.org/0000-0000-0000-0000)."))
      }
      if (embargoRequestType && (is.null(ctb$embargoRequestType) || !ctb$embargoRequestType %in% c(1, 2))) {
        problems = c(problems, paste0(label, ": 'embargoRequestType' must be 1 (contact me) or 2 (citation only)."))
      }
    }
    if (!"ContactPerson" %in% allRoles) {
      problems = c(problems, "At least one contributor must have the role 'ContactPerson'.")
    }
  }

  # Funding
  # ============================================================================
  problems = c(problems, .checkFunding(md$funding))

  # Related identifiers
  # ============================================================================
  for (ri in md$relatedIdentifiers) {
    if (!is.list(ri) || !isString(ri$relationType) || !isString(ri$relatedIdentifier) ||
      !isString(ri$relatedIdentifierType)) {
      problems = c(problems, "Each related identifier needs 'relationType', 'relatedIdentifier' and 'relatedIdentifierType'.")
    }
  }

  return(unique(problems))
}

#' Build the suggested citation of an MR1 data package
#' @param md named list with package metadata
#' @param year year of publication
#' @return character string
#' @noRd
.buildCitation = function(md, year) {
  authors = vapply(md$contributors, function(ctb) {
    if (!is.null(ctb$familyName) && !is.null(ctb$givenName)) {
      initials = paste0(substr(strsplit(ctb$givenName, "[ -]")[[1]], 1, 1), collapse = "")
      paste(ctb$familyName, initials)
    } else {
      ctb$title
    }
  }, character(1))
  citation = paste0(
    paste(authors, collapse = ", "), " (", year, ") ", md$title,
    ". Version ", md$version, "."
  )
  if (!is.null(md$id)) citation = paste(citation, md$id)
  return(citation)
}

#' Convert a vector to a JSON array, also when it has length 1
#' @noRd
.jsonArray = function(x) {
  if (is.null(x)) {
    return(NULL)
  }
  return(I(x))
}

#' Complete MR1 data package metadata with properties derived from the data
#' @param md named list with checked package metadata
#' @param siteData site table of the package
#' @param echoData echo table of the package
#' @param startTime,stopTime POSIXct, time window of the package
#' @param timeZone data frame with radarTimeZone and targetTimeZone
#' @param filterParameters named list with the applied filters
#' @param dbName name of the database
#' @return named list with the package-level properties
#' @noRd
.completePackageMetadata = function(md, siteData, echoData, startTime, stopTime,
                                    timeZone, filterParameters, dbName) {
  # Temporal coverage and embargo
  # ============================================================================
  startDate = as.Date(startTime, tz = timeZone$targetTimeZone)
  endDate = as.Date(stopTime, tz = timeZone$targetTimeZone)
  if (is.null(md$embargo)) {
    embargo = seq(endDate, by = paste(.mr1dpDefaultEmbargoYears, "years"), length.out = 2)[2]
  } else {
    embargo = as.Date(md$embargo)
  }

  # Licences: fill in the URL of known licences
  # ============================================================================
  licenses = lapply(md$licenses, function(lic) {
    lic$path = lic$path %||% unname(.mr1dpLicenses[lic$name])
    lic
  })

  # Contributors: make sure roles are written as JSON arrays
  # ============================================================================
  contributors = lapply(md$contributors, function(ctb) {
    ctb$roles = .jsonArray(unlist(ctb$roles))
    ctb
  })

  # Package-level properties (Frictionless names where available)
  # ============================================================================
  created = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  out = list(
    name = tolower(md$campaignID),
    id = md$id,
    title = md$title,
    description = md$description,
    version = md$version,
    created = created,
    campaignID = md$campaignID,
    owner = md$owner,
    licenses = licenses,
    embargo = format(embargo, "%Y-%m-%d"),
    keywords = .jsonArray(unlist(md$keywords)),
    contributors = contributors,
    funding = .cleanFunding(md$funding),
    relatedIdentifiers = md$relatedIdentifiers,
    bibliographicCitation = md$bibliographicCitation %||%
      .buildCitation(md, format(Sys.Date(), "%Y")),
    spatial = list(
      type        = "Point",
      coordinates = .jsonArray(c(siteData$longitude[1], siteData$latitude[1]))
    ),
    temporal = list(
      start = format(startDate, "%Y-%m-%d"),
      end   = format(endDate, "%Y-%m-%d")
    ),
    site = list(
      siteID    = siteData$siteID[1],
      siteCode  = siteData$siteCode[1],
      siteName  = siteData$siteName[1],
      latitude  = siteData$latitude[1],
      longitude = siteData$longitude[1],
      altitude  = siteData$altitude[1]
    ),
    "mr1dp:filterParameters" = filterParameters,
    "mr1dp:provenance" = list(
      database             = dbName,
      birdscanR            = as.character(utils::packageVersion("birdscanR")),
      radarType            = siteData$type[1],
      radarSerialNo        = siteData$serialNo[1],
      radarTimeZone        = timeZone$radarTimeZone,
      targetTimeZone       = timeZone$targetTimeZone,
      classifierVersion    = .jsonArray(sort(unique(stats::na.omit(echoData$classifierVersion)))),
      batClassifierVersion = .jsonArray(sort(unique(stats::na.omit(echoData$batClassifierVersion))))
    )
  )

  # Drop empty properties (NULL), keep the order
  # ============================================================================
  out = out[!vapply(out, is.null, logical(1))]
  return(out)
}
