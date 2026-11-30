#' @title Cite MR1 Data Packages
#' @author Birgen Haest
#' @description [citeDataPackages()] gives the references to cite for the MR1
#' data packages used in a study, following the citation rule of the BirdScan
#' MR1 community:
#' 1. up to 3 data packages: cite each data package;
#' 2. more than 3 data packages: cite their **owner collections** (e.g. the
#'    collection of the Swiss Ornithological Institute);
#' 3. more than 3 owner collections: cite the **community collection** of the
#'    BirdScan MR1 community.
#'
#' The collections are found through the `IsPartOf` links of the Zenodo
#' records (see [uploadCollectionToZenodo()]). Packages that are not in an
#' owner collection (or owner collections not in a community collection) are
#' cited themselves, with a warning. Data packages are cited in the version
#' that was used; collections in their latest version.
#'
#' The references are built from the Zenodo metadata: creators, year of
#' publication, title, version, publisher (Zenodo) and DOI.
#' @param x The data packages used: a data package or a list of data packages
#' (read with [readDataPackageFromZenodo()], or any MR1 data package with its
#' Zenodo DOI as `id`), a merged data package ([mergeDataPackages()]), or a
#' character vector with the DOIs of the data packages (or collections, of
#' which all members are counted).
#' @param sandbox logical. Are the records on the Zenodo sandbox
#' (<https://sandbox.zenodo.org>)? Only used for DOIs and packages without
#' Zenodo information (`mr1dp:zenodo`). Default is `FALSE`.
#' @param token Zenodo personal access token. Not needed for public records.
#' Default is the environment variable `ZENODO_TOKEN` (or
#' `ZENODO_SANDBOX_TOKEN`), if set.
#'
#' @return A data frame of class `mr1dpCitation`, with one row per reference
#' and the columns `level` (`"package"`, `"owner collection"` or
#' `"community collection"`), `doi`, `title`, `text` (plain-text reference)
#' and `bibtex` (BibTeX entry). Printing it shows the references as text; use
#' [utils::toBibtex()] to get the BibTeX entries.
#' @family read file functions
#' @export
#' @examples
#' \dontrun{
#' # Read data packages from Zenodo and cite them
#' # ===========================================================================
#' dataPackages = readDataPackageFromZenodo(
#'   doi   = c("10.5281/zenodo.1234567", "10.5281/zenodo.2345678"),
#'   merge = FALSE
#' )
#' references = citeDataPackages(dataPackages)
#' references
#'
#' # BibTeX entries for a reference manager
#' # ===========================================================================
#' writeLines(toBibtex(references), "references.bib")
#' }
citeDataPackages = function(x, sandbox = FALSE, token = NULL) {
  # Input validation
  # ==============================================================================
  .checkHttr2()
  if (!is.logical(sandbox) || length(sandbox) != 1 || is.na(sandbox)) {
    stop("'sandbox' must be a single logical value (TRUE or FALSE).")
  }

  # The Zenodo records of the data packages used
  # ==============================================================================
  used = .usedPackageIds(x, sandbox)
  sandbox = used$sandbox
  token = .zenodoReadToken(token, sandbox)
  baseUrl = .zenodoBaseUrl(sandbox)
  packages = list()
  for (id in used$ids) {
    for (rec in .zenodoPackageRecords(id, baseUrl, token)) {
      key = rec$conceptdoi %||% rec$doi
      if (is.null(packages[[key]])) packages[[key]] = rec
    }
  }
  if (length(packages) == 0) {
    stop("No data packages found to cite.")
  }

  # Apply the citation rule: packages, owner collections, community collection
  # ==============================================================================
  cited = lapply(packages, function(rec) list(record = rec, level = "package"))
  if (length(packages) > 3) {
    cited = .citeParents(cited, "owner collection", baseUrl, token)
    nOwner = sum(vapply(cited, function(item) identical(item$level, "owner collection"), logical(1)))
    if (nOwner > 3) {
      cited = .citeParents(cited, "community collection", baseUrl, token, onlyLevel = "owner collection")
    }
  }

  # References
  # ==============================================================================
  out = data.frame(
    level  = vapply(cited, function(item) item$level, character(1)),
    doi    = vapply(cited, function(item) item$record$doi, character(1)),
    title  = vapply(cited, function(item) item$record$metadata$title %||% NA_character_, character(1)),
    text   = vapply(cited, function(item) .citationText(item$record), character(1)),
    bibtex = vapply(cited, function(item) .citationBibtex(item$record), character(1)),
    stringsAsFactors = FALSE
  )
  out = out[order(match(out$level, c("community collection", "owner collection", "package"))), , drop = FALSE]
  rownames(out) = NULL
  attr(out, "nPackages") = length(packages)
  class(out) = c("mr1dpCitation", class(out))
  out
}

#' @export
print.mr1dpCitation = function(x, ...) {
  # Subsets without the reference columns print as data frame
  if (!all(c("level", "text") %in% names(x))) {
    return(print(as.data.frame(unclass(x), stringsAsFactors = FALSE), ...))
  }
  n = attr(x, "nPackages")
  cat(paste0(
    "References",
    if (!is.null(n)) paste0(" for ", n, " MR1 data package", if (n != 1) "s"),
    " (cited as: ", paste(unique(x$level), collapse = ", "), "):\n\n"
  ))
  cat(paste0(x$text, collapse = "\n\n"), "\n")
  invisible(x)
}

#' @exportS3Method utils::toBibtex
toBibtex.mr1dpCitation = function(object, ...) {
  structure(unlist(strsplit(paste(object$bibtex, collapse = "\n\n"), "\n", fixed = TRUE)), class = "Bibtex")
}

#' DOIs (or record IDs) of the data packages used
#' @return list with `ids` and `sandbox`
#' @noRd
.usedPackageIds = function(x, sandbox) {
  idOf = function(p) {
    zenodo = p[["mr1dp:zenodo"]]
    if (!is.null(zenodo$doi)) {
      return(list(id = zenodo$doi, sandbox = isTRUE(zenodo$sandbox)))
    }
    if (.isZenodoId(p$id)) {
      return(list(id = p$id, sandbox = sandbox))
    }
    stop(paste0(
      "Data package ", p$campaignID %||% p$name %||% "", " has no Zenodo DOI, so it cannot be cited through Zenodo.",
      if (!is.null(p$bibliographicCitation)) paste0(" Its suggested citation: ", p$bibliographicCitation)
    ), call. = FALSE)
  }
  if (is.character(x) || is.numeric(x)) {
    .checkZenodoIds(x)
    return(list(ids = as.character(x), sandbox = sandbox))
  }
  if (inherits(x, "datapackage")) {
    if (!is.null(x[["mr1dp:campaigns"]])) {
      found = lapply(x[["mr1dp:campaigns"]], idOf)
    } else {
      found = list(idOf(x))
    }
  } else if (is.list(x) && length(x) > 0 && all(vapply(x, function(p) inherits(p, "datapackage"), logical(1)))) {
    found = list()
    for (p in x) {
      if (!is.null(p[["mr1dp:campaigns"]])) {
        found = c(found, lapply(p[["mr1dp:campaigns"]], idOf))
      } else {
        found = c(found, list(idOf(p)))
      }
    }
  } else {
    stop("'x' must be a data package, a list of data packages, or a character vector with DOIs.")
  }
  sandboxes = unique(vapply(found, function(f) f$sandbox, logical(1)))
  if (length(sandboxes) > 1) {
    stop("The data packages come from both Zenodo and the Zenodo sandbox; cite them separately.")
  }
  list(ids = vapply(found, function(f) f$id, character(1)), sandbox = sandboxes)
}

#' Replace cited records by the collections they are part of
#' @param cited list of list(record, level)
#' @param parentLevel level of the parents, e.g. "owner collection"
#' @param onlyLevel only records of this level are replaced (default: all)
#' @return list of list(record, level)
#' @noRd
.citeParents = function(cited, parentLevel, baseUrl, token, onlyLevel = NULL) {
  out = list()
  orphans = character(0)
  for (item in cited) {
    if (!is.null(onlyLevel) && !identical(item$level, onlyLevel)) {
      out[[length(out) + 1]] = item
      next
    }
    parent = .parentCollection(item$record, baseUrl, token)
    if (is.null(parent)) {
      orphans = c(orphans, item$record$doi)
      out[[length(out) + 1]] = item
      next
    }
    key = parent$conceptdoi %||% parent$doi
    known = vapply(out, function(o) identical(o$record$conceptdoi %||% o$record$doi, key), logical(1))
    if (!any(known)) out[[length(out) + 1]] = list(record = parent, level = parentLevel)
  }
  if (length(orphans) > 0) {
    warning(paste0(
      "Not part of a", if (grepl("^owner", parentLevel)) "n", " ", parentLevel, ", so cited themselves: ",
      paste(orphans, collapse = ", ")
    ), call. = FALSE)
  }
  out
}

#' The MR1 collection (latest version) a record is part of, or NULL
#' @noRd
.parentCollection = function(rec, baseUrl, token) {
  isPartOf = Filter(function(ri) identical(tolower(ri$relation %||% ""), "ispartof"), rec$metadata$related_identifiers %||% list())
  for (ri in isPartOf) {
    if (!.isZenodoId(ri$identifier)) next
    parent = tryCatch(.zenodoRecord(ri$identifier, baseUrl, token), error = function(e) NULL)
    if (!is.null(parent) && identical(.zenodoRecordKind(parent), "collection")) {
      return(parent)
    }
  }
  NULL
}

#' Creators of a Zenodo record as list(family, given) or list(name)
#' @noRd
.citationCreators = function(rec) {
  lapply(rec$metadata$creators %||% list(), function(cr) {
    parts = strsplit(cr$name %||% "", ",\\s*")[[1]]
    if (length(parts) >= 2) list(family = parts[1], given = paste(parts[-1], collapse = " ")) else list(name = cr$name)
  })
}

#' Plain-text reference of a Zenodo record
#' @noRd
.citationText = function(rec) {
  authors = vapply(.citationCreators(rec), function(cr) {
    if (!is.null(cr$family)) {
      paste(cr$family, paste0(substr(strsplit(cr$given, "[ -]")[[1]], 1, 1), collapse = ""))
    } else {
      cr$name
    }
  }, character(1))
  year = substr(rec$metadata$publication_date %||% "", 1, 4)
  paste0(
    paste(authors, collapse = ", "), " (", year, ") ", rec$metadata$title, ".",
    if (!is.null(rec$metadata$version)) paste0(" Version ", rec$metadata$version, "."),
    " Zenodo. https://doi.org/", rec$doi
  )
}

#' BibTeX entry of a Zenodo record
#' @noRd
.citationBibtex = function(rec) {
  authors = vapply(.citationCreators(rec), function(cr) {
    if (!is.null(cr$family)) paste0(cr$family, ", ", cr$given) else paste0("{", cr$name, "}")
  }, character(1))
  fields = c(
    author    = paste(authors, collapse = " and "),
    title     = paste0("{", rec$metadata$title, "}"),
    year      = substr(rec$metadata$publication_date %||% "", 1, 4),
    version   = rec$metadata$version %||% NA_character_,
    publisher = "Zenodo",
    doi       = rec$doi,
    url       = paste0("https://doi.org/", rec$doi)
  )
  fields = fields[!is.na(fields) & nzchar(fields)]
  paste0(
    "@misc{zenodo_", rec$id, ",\n",
    paste0("  ", names(fields), " = {", fields, "}", collapse = ",\n"),
    "\n}"
  )
}
