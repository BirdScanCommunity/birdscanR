#' @title Read MR1 Data Packages from Zenodo
#' @author Birgen Haest
#' @description [readDataPackageFromZenodo()] downloads one or more MR1 data
#' packages from [Zenodo](https://zenodo.org) and reads them as Frictionless
#' Data Packages, as created by [createDataPackage()]. Give the DOI of:
#' * a **data package** (campaign). A version DOI reads that version; the
#'   concept DOI reads the latest version;
#' * a **collection** (see [uploadCollectionToZenodo()]): all its members are
#'   read, i.e. the latest version of each campaign of an owner collection, or
#'   of each campaign of each owner collection of the community collection.
#'
#' The files are downloaded to `outputDirPath`, in one folder per Zenodo
#' record. Files that were already downloaded (same checksum) are not
#' downloaded again. If the connection is lost or Zenodo is briefly not
#' available, the download is tried again up to 3 times. A file is only saved
#' when it is complete (same checksum as on Zenodo); after an error, run the
#' function again to download the files that are still missing. Each package gets the property `mr1dp:zenodo`, with the
#' DOI, concept DOI, version and the collections (`isPartOf`) of its Zenodo
#' record. [citeDataPackages()] uses these to cite the data.
#'
#' With several packages, `merge = TRUE` (default) merges them into one data
#' package with [mergeDataPackages()]; `merge = FALSE` returns a list of
#' separate packages.
#'
#' Data files under embargo cannot be downloaded, except by the owner of the
#' record (with their token). These records are skipped with a warning that
#' shows the end of the embargo and the contact person(s) for data requests.
#' @param doi Character vector with the DOIs (e.g.
#' `"https://doi.org/10.5281/zenodo.1234567"` or `"10.5281/zenodo.1234567"`) or
#' record IDs of the Zenodo records to read: data packages and/or collections.
#' @param outputDirPath Directory to download the files to. Default is a
#' folder `birdscanR_zenodo` in the temporary directory of the R session; use a
#' permanent directory to keep the files.
#' @param merge logical. If `TRUE` (default), several packages are merged into
#' one with [mergeDataPackages()]. If `FALSE`, a list of packages, named by
#' campaign ID, is returned.
#' @param sandbox logical. If `TRUE`, read from the Zenodo sandbox
#' (<https://sandbox.zenodo.org>). Default is `FALSE`.
#' @param token Zenodo personal access token, only needed to download files of
#' your own records under embargo. Default is the environment variable
#' `ZENODO_TOKEN` (or `ZENODO_SANDBOX_TOKEN` if `sandbox = TRUE`), if set.
#' Public records are read without token.
#' @param overwrite logical. If `TRUE`, files are downloaded again even if they
#' are already in `outputDirPath`. Default is `FALSE`.
#'
#' @return One data package (class `mr1dp` and `datapackage`) if one package
#' is read or `merge = TRUE`; otherwise a named list of data packages. Read a
#' resource as a data frame with [frictionless::read_resource()].
#' @family read file functions
#' @export
#' @examples
#' \dontrun{
#' # Read a data package from Zenodo
#' # ===========================================================================
#' dataPackage = readDataPackageFromZenodo(
#'   doi           = "https://doi.org/10.5281/zenodo.1234567",
#'   outputDirPath = file.path(".", "zenodo")
#' )
#' echoData = frictionless::read_resource(dataPackage, "echo_data")
#'
#' # Read all campaigns of a collection, as separate packages
#' # ===========================================================================
#' dataPackages = readDataPackageFromZenodo(
#'   doi   = "https://doi.org/10.5281/zenodo.7654321",
#'   merge = FALSE
#' )
#'
#' # Cite the data
#' # ===========================================================================
#' citeDataPackages(dataPackages)
#' }
readDataPackageFromZenodo = function(doi,
                                     outputDirPath = file.path(tempdir(), "birdscanR_zenodo"),
                                     merge = TRUE,
                                     sandbox = FALSE,
                                     token = NULL,
                                     overwrite = FALSE) {
  # Input validation
  # ==============================================================================
  .checkHttr2()
  .checkZenodoIds(doi)
  if (!is.character(outputDirPath) || length(outputDirPath) != 1) {
    stop("'outputDirPath' must be a single character string.")
  }
  for (arg in c("merge", "sandbox", "overwrite")) {
    value = get(arg)
    if (!is.logical(value) || length(value) != 1 || is.na(value)) {
      stop(paste0("'", arg, "' must be a single logical value (TRUE or FALSE)."))
    }
  }
  token = .zenodoReadToken(token, sandbox)
  baseUrl = .zenodoBaseUrl(sandbox)

  # Find the data package records (members of collections included)
  # ==============================================================================
  records = .zenodoPackageRecords(doi, baseUrl, token)

  # Download and read each package
  # ==============================================================================
  packages = lapply(records, function(rec) {
    packageDir = file.path(outputDirPath, paste0("zenodo_", rec$id))
    .downloadZenodoRecordFiles(rec, packageDir, token, overwrite)
    package = suppressMessages(frictionless::read_package(file.path(packageDir, "datapackage.json")))
    package[["mr1dp:zenodo"]] = .zenodoInfo(rec, sandbox)
    class(package) = unique(c("mr1dp", class(package)))
    message(paste0(
      "Read ", package$campaignID %||% package$name, " (version ", rec$metadata$version %||% "?", ", ",
      rec$doi, ") from ", packageDir
    ))
    package
  })
  names(packages) = vapply(packages, function(p) p$campaignID %||% p$name %||% "", character(1))

  if (length(packages) == 1) {
    return(packages[[1]])
  }
  if (merge) {
    return(mergeDataPackages(packages))
  }
  packages
}

#' Check that x is a vector of Zenodo DOIs or record IDs
#' @noRd
.checkZenodoIds = function(x) {
  if (!(is.character(x) || is.numeric(x)) || length(x) == 0 || anyNA(x)) {
    stop("'doi' must be a character vector with DOIs or record IDs of Zenodo records.")
  }
  notZenodo = x[!vapply(x, .isZenodoId, logical(1))]
  if (length(notZenodo) > 0) {
    stop(paste0("Not a Zenodo DOI or record ID: ", paste(notZenodo, collapse = ", ")))
  }
  invisible(TRUE)
}

#' Get a published Zenodo record (records API)
#' @description A version DOI or record ID gives that version; a concept DOI
#' gives the latest version.
#' @noRd
.zenodoRecord = function(x, baseUrl, token) {
  tryCatch(
    .zenodoRequest(paste0(baseUrl, "/api/records/", .zenodoRecordId(x)), token),
    error = function(e) {
      stop(paste0(x, " is not a published Zenodo record", if (grepl("sandbox", baseUrl)) " in the sandbox", ": ", conditionMessage(e)), call. = FALSE)
    }
  )
}

#' Kind of an MR1 Zenodo record: "package", "collection" or NA
#' @noRd
.zenodoRecordKind = function(rec) {
  keys = vapply(rec$files %||% list(), function(f) f$key %||% "", character(1))
  if ("datapackage.json" %in% keys) {
    "package"
  } else if ("members.csv" %in% keys) {
    "collection"
  } else {
    NA_character_
  }
}

#' Read the member list of a collection record
#' @return data frame (members.csv)
#' @noRd
.zenodoCollectionMembers = function(rec, token) {
  file = Filter(function(f) identical(f$key, "members.csv"), rec$files)[[1]]
  path = tempfile(fileext = ".csv")
  on.exit(unlink(path), add = TRUE)
  .zenodoDownload(file$links$self, token, path, checksum = file$checksum)
  utils::read.csv(path, stringsAsFactors = FALSE, encoding = "UTF-8")
}

#' Find the data package records of Zenodo DOIs, expanding collections
#' @param doi DOIs or record IDs of packages and/or collections
#' @param maxDepth maximum depth of nested collections
#' @return list of Zenodo records (records API) of data packages, one per
#' concept DOI
#' @noRd
.zenodoPackageRecords = function(doi, baseUrl, token, maxDepth = 2) {
  records = list()
  inaccessible = character(0)
  seenCollections = character(0)
  resolve = function(x, depth) {
    rec = .zenodoRecord(x, baseUrl, token)
    kind = .zenodoRecordKind(rec)
    if (identical(kind, "package")) {
      key = rec$conceptdoi %||% rec$doi
      if (!is.null(records[[key]])) {
        if (!identical(records[[key]]$id, rec$id)) {
          warning(paste0(
            "Two versions of ", key, " were requested (", records[[key]]$doi, " and ", rec$doi,
            "); only the first one is read."
          ), call. = FALSE)
        }
      } else {
        records[[key]] <<- rec
      }
    } else if (identical(kind, "collection")) {
      if (depth >= maxDepth) {
        stop(paste0("Collection ", rec$doi, " is nested too deeply (more than ", maxDepth, " levels)."))
      }
      collectionKey = rec$conceptdoi %||% rec$doi
      if (collectionKey %in% seenCollections) {
        return(invisible())
      }
      seenCollections <<- c(seenCollections, collectionKey)
      members = .zenodoCollectionMembers(rec, token)
      for (member in members$conceptDoi) resolve(member, depth + 1)
    } else if (length(rec$files %||% list()) == 0) {
      inaccessible <<- c(inaccessible, .zenodoNoFilesMessage(rec))
    } else {
      stop(paste0(rec$doi, " is neither an MR1 data package (no datapackage.json) nor an MR1 collection (no members.csv)."), call. = FALSE)
    }
    invisible()
  }
  for (x in doi) resolve(x, 0)
  if (length(records) == 0 && length(inaccessible) > 0) {
    stop(paste(inaccessible, collapse = "
"), call. = FALSE)
  }
  if (length(inaccessible) > 0) {
    warning(paste0(
      length(inaccessible), " record(s) skipped:
", paste0("- ", inaccessible, collapse = "
")
    ), call. = FALSE)
  }
  unname(records)
}

#' Message for a record whose files cannot be accessed (e.g. embargo)
#' @noRd
.zenodoNoFilesMessage = function(rec) {
  md = rec$metadata
  paste0(
    "The files of Zenodo record ", rec$doi, " cannot be accessed",
    if (identical(md$access_right, "embargoed")) paste0(": they are under embargo until ", md$embargo_date),
    ".", if (!is.null(md$notes)) paste0(" ", md$notes),
    " Owners of the record can download them with their Zenodo token ('token')."
  )
}

#' Download the files of a Zenodo record, skipping files already present
#' @noRd
.downloadZenodoRecordFiles = function(rec, dir, token, overwrite) {
  if (length(rec$files %||% list()) == 0) {
    stop(.zenodoNoFilesMessage(rec), call. = FALSE)
  }
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  for (f in rec$files) {
    path = file.path(dir, f$key)
    if (!overwrite && .hasZenodoChecksum(path, f$checksum)) {
      next
    }
    tryCatch(
      .zenodoDownload(f$links$self, token, path, checksum = f$checksum),
      error = function(e) {
        stop(paste0(
          "Download of ", f$key, " from ", rec$doi, " failed: ", conditionMessage(e),
          if (!identical(rec$metadata$access_right, "open")) paste0(" ", .zenodoNoFilesMessage(rec))
        ), call. = FALSE)
      }
    )
  }
  invisible(dir)
}

#' Zenodo information of a record, stored in the package as `mr1dp:zenodo`
#' @noRd
.zenodoInfo = function(rec, sandbox) {
  isPartOf = Filter(function(ri) identical(tolower(ri$relation %||% ""), "ispartof"), rec$metadata$related_identifiers %||% list())
  list(
    doi        = rec$doi,
    conceptDoi = rec$conceptdoi %||% rec$doi,
    recordId   = as.integer(rec$id),
    version    = rec$metadata$version,
    sandbox    = sandbox,
    isPartOf   = I(unlist(lapply(isPartOf, function(ri) ri$identifier)) %||% character(0))
  )
}
