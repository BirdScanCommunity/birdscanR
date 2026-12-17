#' @title Merge MR1 Data Packages
#' @author Birgen Haest
#' @description [mergeDataPackages()] merges MR1 data packages of several
#' campaigns, e.g. read with [readDataPackageFromZenodo()] or created with
#' [createDataPackage()], into one data package. Each resource (`echo_data`,
#' `protocol_data`, `blind_times`, `sunrise_sunset`, `site_data`) holds the
#' rows of all campaigns, with the campaign in the first column, `campaignID`.
#'
#' IDs such as `echo` and `protocolID` are only unique within a campaign, so
#' they are kept as they are, and the primary and foreign keys of the merged
#' package include `campaignID`. Columns that are missing in some packages are
#' filled with `NA`.
#'
#' The merged package keeps the metadata of each campaign in the property
#' `mr1dp:campaigns` (title, version, DOI, owner, licences, embargo, period,
#' site, suggested citation and Zenodo information), and lists the packages as
#' `sources`. Contributors, funding, licences and keywords are combined; contributors
#' with the same ORCID (or name) are listed once. Use [citeDataPackages()] to
#' cite the merged data.
#'
#' A merged package is meant for analysis, not for publication:
#' [validateDataPackage()] checks packages of single campaigns. Write it to disk
#' with [frictionless::write_package()] if needed.
#' @param packages list of MR1 data packages (class `mr1dp` or
#' `datapackage`), each with a different `campaignID`.
#'
#' @return A data package (class `mr1dp` and `datapackage`) with the merged
#' resources as data frames. Read a resource with
#' [frictionless::read_resource()].
#' @family read file functions
#' @export
#' @examples
#' \donttest{
#' # Create two data packages of the example data (two days, as if they were
#' # two campaigns)
#' # ===========================================================================
#' dbData = readRDS(system.file("extdata",
#'   "CH_Sempach_2024_SEP24_25_DataExtract.rds",
#'   package = "birdscanR"
#' ))
#' metadata = yaml::read_yaml(system.file("extdata", "dataPackage",
#'   "metadataTemplate.yaml",
#'   package = "birdscanR"
#' ))
#' day1 = createDataPackage(dbData,
#'   metadata = utils::modifyList(metadata, list(campaignID = "CH_Sempach_2024_day1")),
#'   timeRangeTargetTZ = c("2024-09-24 00:00", "2024-09-24 23:59")
#' )
#' day2 = createDataPackage(dbData,
#'   metadata = utils::modifyList(metadata, list(campaignID = "CH_Sempach_2024_day2")),
#'   timeRangeTargetTZ = c("2024-09-25 00:00", "2024-09-25 23:59")
#' )
#'
#' # Merge them
#' # ===========================================================================
#' merged = mergeDataPackages(list(day1, day2))
#' echoData = frictionless::read_resource(merged, "echo_data")
#' table(echoData$campaignID)
#' }
mergeDataPackages = function(packages) {
  # Input validation
  # ==============================================================================
  if (inherits(packages, "datapackage") || !is.list(packages) || length(packages) == 0) {
    stop("'packages' must be a list of MR1 data packages.")
  }
  isPackage = vapply(packages, function(p) inherits(p, "datapackage"), logical(1))
  if (!all(isPackage)) {
    stop("All elements of 'packages' must be data packages (class 'datapackage').")
  }
  if (any(vapply(packages, function(p) !is.null(p[["mr1dp:campaigns"]]), logical(1)))) {
    stop("Merged packages cannot be merged again; merge the original packages instead.")
  }
  campaignIDs = vapply(packages, function(p) {
    id = p$campaignID %||% NA_character_
    if (!is.character(id) || length(id) != 1) NA_character_ else id
  }, character(1))
  if (anyNA(campaignIDs)) {
    stop("Each data package must have a 'campaignID'.")
  }
  if (anyDuplicated(campaignIDs)) {
    stop(paste0(
      "Each data package must have a different 'campaignID'. Duplicated: ",
      paste(unique(campaignIDs[duplicated(campaignIDs)]), collapse = ", ")
    ))
  }

  # Merge each resource, with campaignID as first column
  # ==============================================================================
  resourceNames = unique(unlist(lapply(packages, frictionless::resources)))
  resources = list()
  for (r in resourceNames) {
    withResource = which(vapply(packages, function(p) r %in% frictionless::resources(p), logical(1)))
    tables = lapply(withResource, function(i) {
      df = suppressMessages(frictionless::read_resource(packages[[i]], r))
      df = as.data.frame(df, stringsAsFactors = FALSE)
      cbind(data.frame(campaignID = rep(campaignIDs[i], nrow(df)), stringsAsFactors = FALSE), df)
    })
    merged = tryCatch(
      dplyr::bind_rows(tables),
      error = function(e) {
        stop(paste0("The resource '", r, "' cannot be merged: ", conditionMessage(e)), call. = FALSE)
      }
    )
    schemas = lapply(withResource, function(i) frictionless::get_schema(packages[[i]], r))
    schema = .mergeSchemas(schemas)
    merged = merged[, vapply(schema$fields, function(f) f$name, character(1)), drop = FALSE]
    firstResource = Filter(function(x) identical(x$name, r), packages[[withResource[1]]]$resources)[[1]]
    resources[[r]] = list(
      data = merged,
      schema = schema,
      title = firstResource$title,
      description = firstResource$description
    )
  }

  # Package-level metadata
  # ==============================================================================
  properties = .mergedPackageMetadata(packages, campaignIDs)
  mergedPackage = frictionless::create_package(properties)
  for (r in names(resources)) {
    mergedPackage = frictionless::add_resource(
      package       = mergedPackage,
      resource_name = r,
      data          = resources[[r]]$data,
      schema        = resources[[r]]$schema,
      title         = resources[[r]]$title,
      description   = resources[[r]]$description
    )
  }
  class(mergedPackage) = unique(c("mr1dp", class(mergedPackage)))
  mergedPackage
}

#' Merge the Table Schemas of a resource of several packages
#' @description Fields of the first schema first, then fields only in the
#' other schemas; `campaignID` is added as first field and to the keys.
#' @param schemas list of Table Schemas
#' @return Table Schema
#' @noRd
.mergeSchemas = function(schemas) {
  fields = list()
  for (schema in schemas) {
    for (field in schema$fields) {
      if (!field$name %in% names(fields)) fields[[field$name]] = field
    }
  }
  campaignField = list(
    name = "campaignID",
    type = "string",
    description = "Campaign identifier (<country code>_<site>_<year>) of the data package the row comes from."
  )
  schema = list(fields = unname(c(list(campaignField), fields)))

  primaryKey = unlist(schemas[[1]]$primaryKey)
  if (length(primaryKey) > 0) {
    schema$primaryKey = I(c("campaignID", primaryKey))
  }
  if (length(schemas[[1]]$foreignKeys) > 0) {
    schema$foreignKeys = lapply(schemas[[1]]$foreignKeys, function(fk) {
      list(
        fields = I(c("campaignID", unlist(fk$fields))),
        reference = list(
          resource = fk$reference$resource,
          fields = I(c("campaignID", unlist(fk$reference$fields)))
        )
      )
    })
  }
  schema
}

#' Package-level metadata of a merged package
#' @noRd
.mergedPackageMetadata = function(packages, campaignIDs) {
  # Metadata of each campaign
  # ============================================================================
  campaigns = lapply(seq_along(packages), function(i) {
    p = packages[[i]]
    out = list(
      campaignID            = campaignIDs[i],
      title                 = p$title,
      version               = p$version,
      id                    = p$id,
      owner                 = p$owner,
      funding               = p$funding,
      licenses              = p$licenses,
      embargo               = p$embargo,
      temporal              = p$temporal,
      site                  = p$site,
      bibliographicCitation = p$bibliographicCitation,
      "mr1dp:zenodo"        = p[["mr1dp:zenodo"]]
    )
    out[!vapply(out, is.null, logical(1))]
  })
  names(campaigns) = campaignIDs

  # Combined contributors (one per ORCID or name), funding, licences and keywords
  # ============================================================================
  contributors = list()
  for (p in packages) {
    for (ctb in p$contributors) {
      key = ctb$path %||% ctb$title %||% ""
      if (!key %in% names(contributors)) contributors[[key]] = ctb
    }
  }
  funding = list()
  for (p in packages) {
    for (entry in p$funding) {
      key = paste(entry$funderIdentifier %||% entry$funderName, entry$awardNumber %||% entry$awardTitle %||% "")
      if (!key %in% names(funding)) funding[[key]] = entry
    }
  }
  licenses = list()
  for (p in packages) {
    for (lic in p$licenses) {
      if (!(lic$name %||% "") %in% names(licenses)) licenses[[lic$name %||% ""]] = lic
    }
  }
  starts = unlist(lapply(packages, function(p) p$temporal$start))
  ends = unlist(lapply(packages, function(p) p$temporal$end))

  out = list(
    name = "mr1_merged",
    title = paste0("Merged MR1 data packages: ", paste(campaignIDs, collapse = ", ")),
    description = paste0(
      "MR1 data packages of ", length(packages), " campaigns, merged with the R package birdscanR. ",
      "The column campaignID identifies the campaign of each row; the metadata of each campaign are in mr1dp:campaigns. ",
      "Cite the data with birdscanR::citeDataPackages()."
    ),
    created = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    licenses = unname(licenses),
    keywords = .jsonArray(unique(unlist(lapply(packages, function(p) p$keywords)))),
    contributors = unname(contributors),
    funding = if (length(funding) > 0) unname(funding),
    sources = lapply(seq_along(packages), function(i) {
      src = list(title = packages[[i]]$title %||% campaignIDs[i], path = packages[[i]]$id)
      src[!vapply(src, is.null, logical(1))]
    }),
    temporal = if (length(starts) > 0 && length(ends) > 0) list(start = min(starts), end = max(ends)),
    "mr1dp:campaigns" = campaigns
  )
  out[!vapply(out, is.null, logical(1))]
}
