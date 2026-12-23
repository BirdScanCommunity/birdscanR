# Use MR1 data packages as input of computeMTR(), computeDensity() and
# createVPTS() (argument `dataPackage`).

#' Data of the campaigns in an MR1 data package, as computation inputs
#' @param dataPackage MR1 data package (object), or the path of its folder or
#' of its `datapackage.json`.
#' @param campaignID optional. Campaign(s) to use from a merged package.
#' @param timeZone optional. Time zone for the computations; default is the
#' target time zone of the package.
#' @return named list (by campaign ID) of lists with campaignID, echoes,
#' protocolData, blindTimes, siteData, sunriseSunset, timeZone and timeRange.
#' @noRd
.dataPackageCampaigns = function(dataPackage, campaignID = NULL, timeZone = NULL) {
  if (is.character(dataPackage) && length(dataPackage) == 1) {
    path = if (dir.exists(dataPackage)) file.path(dataPackage, "datapackage.json") else dataPackage
    if (!file.exists(path)) stop(paste0("No data package found at: ", dataPackage))
    dataPackage = suppressMessages(frictionless::read_package(path))
  }
  if (!inherits(dataPackage, "datapackage")) {
    stop("'dataPackage' must be an MR1 data package, or the path of its folder or datapackage.json.")
  }
  needed = c("echo_data", "protocol_data", "blind_times", "site_data")
  missingResources = setdiff(needed, frictionless::resources(dataPackage))
  if (length(missingResources) > 0) {
    stop(paste0("'dataPackage' is not an MR1 data package; missing: ", paste(missingResources, collapse = ", ")))
  }
  data = lapply(stats::setNames(nm = needed), function(r) as.data.frame(frictionless::read_resource(dataPackage, r)))

  # Campaigns: one, or several in a merged package
  # ============================================================================
  merged = "campaignID" %in% names(data$site_data)
  available = if (merged) unique(data$site_data$campaignID) else dataPackage$campaignID %||% dataPackage$name %||% "campaign"
  if (!is.null(campaignID)) {
    unknown = setdiff(campaignID, available)
    if (length(unknown) > 0) {
      stop(paste0(
        "Campaign(s) not in the data package: ", paste(unknown, collapse = ", "),
        ". Available: ", paste(available, collapse = ", ")
      ))
    }
    available = campaignID
  }

  out = lapply(stats::setNames(nm = available), function(id) {
    d = data
    if (merged) {
      d = lapply(d, function(df) {
        df = df[df$campaignID == id, setdiff(names(df), "campaignID"), drop = FALSE]
        rownames(df) = NULL
        df
      })
    }
    site = d$site_data[1, , drop = FALSE]
    targetTZ = timeZone %||% site$timeZone_targetTZ %||% "UTC"
    radarTZ = site$timeZone_originTZ %||% targetTZ
    d = lapply(d, .restoreTimeZones, targetTZ = targetTZ, radarTZ = radarTZ)
    protocols = d$protocol_data
    if (nrow(protocols) == 0) stop(paste0("Campaign ", id, " has no protocols."))
    measured = c(min(protocols$startTime_targetTZ), max(protocols$stopTime_targetTZ))
    list(
      campaignID = id,
      echoes = d$echo_data,
      protocolData = protocols,
      blindTimes = d$blind_times,
      siteData = d$site_data,
      # The package holds the sunrise/sunset times of its own days only; the
      # computations need some days around them, so they are computed again
      sunriseSunset = twilight(
        timeRange = measured,
        latLon = c(site$latitude, site$longitude),
        timeZone = targetTZ
      ),
      timeZone = targetTZ,
      timeRange = format(measured, "%Y-%m-%d %H:%M", tz = targetTZ)
    )
  })
  out
}

#' Restore the time zones of a resource read from a data package
#' @description Date-times are read in UTC; the `_originTZ` columns are stored
#' as local clock time of the radar.
#' @noRd
.restoreTimeZones = function(df, targetTZ, radarTZ) {
  for (col in names(df)) {
    if (grepl("_originTZ$", col) && is.character(df[[col]])) {
      df[[col]] = as.POSIXct(df[[col]], format = "%Y-%m-%d %H:%M:%OS", tz = radarTZ)
    } else if (inherits(df[[col]], "POSIXct")) {
      attr(df[[col]], "tzone") = targetTZ
    }
  }
  df
}

#' Add manual blind times to the blind times of a data package
#' @description The blind times of a data package already combine the
#' visibility (radar) and manual blind times. The parts of the new manual
#' blind times that are not yet covered by the existing manual blind times are
#' added, and everything is merged again with
#' [mergeVisibilityAndManualBlindTimes()], as when the package was created.
#' @param blindTimes blind times of the package (type, start_targetTZ,
#' stop_targetTZ, protocolID)
#' @param manualBlindTimes data frame with manual blind times, as created by
#' [loadManualBlindTimes()]
#' @param protocolData protocols of the package
#' @return data frame with the blind times
#' @noRd
.addManualBlindTimes = function(blindTimes, manualBlindTimes, protocolData) {
  needed = c("start_targetTZ", "stop_targetTZ", "type")
  if (!is.data.frame(manualBlindTimes) || !all(needed %in% names(manualBlindTimes))) {
    stop("'manualBlindTimes' must be a data frame created by loadManualBlindTimes().")
  }
  tz = attr(blindTimes$start_targetTZ, "tzone") %||% ""
  manualBlindTimes = as.data.frame(manualBlindTimes)[, needed]
  for (col in c("start_targetTZ", "stop_targetTZ")) {
    manualBlindTimes[[col]] = as.POSIXct(manualBlindTimes[[col]], tz = tz)
  }
  manualBlindTimes$type = as.character(manualBlindTimes$type)

  radarTypes = c("visibility", "protocolChange")
  radar = blindTimes[blindTimes$type %in% radarTypes, , drop = FALSE]
  existing = blindTimes[!blindTimes$type %in% radarTypes, needed, drop = FALSE]
  # Manual blind times in the package are interrupted by the protocol changes,
  # so those count as covered too
  covered = blindTimes[blindTimes$type != "visibility", needed, drop = FALSE]
  added = .subtractIntervals(manualBlindTimes, covered)
  if (nrow(added) == 0) {
    message("The manual blind times are already part of the data package.")
    return(blindTimes)
  }
  # Report per given blind time, compared with the manual blind times in the package
  duration = function(df) as.numeric(difftime(df$stop_targetTZ, df$start_targetTZ, units = "secs"))
  remaining = vapply(seq_len(nrow(manualBlindTimes)), function(i) {
    sum(duration(.subtractIntervals(manualBlindTimes[i, , drop = FALSE], existing)))
  }, numeric(1))
  message(paste0(
    "Adding ", sum(remaining > 0), " manual blind time(s) to the blind times of the data package",
    if (any(remaining > 0 & remaining < duration(manualBlindTimes))) " (parts already in the package left out)",
    "."
  ))

  visibilityData = data.frame(
    visibilityLogID = seq_len(nrow(radar)),
    protocolID = radar$protocolID,
    blind_from_targetTZ = radar$start_targetTZ,
    blind_to_targetTZ = radar$stop_targetTZ
  )
  merged = mergeVisibilityAndManualBlindTimes(
    visibilityData = visibilityData,
    manualBlindTimes = rbind(existing, added),
    protocolData = protocolData
  )
  out = .linkBlindTimesToProtocols(merged, protocolData)
  out = out[order(out$start_targetTZ), ]
  rownames(out) = NULL
  out
}

#' Remove from intervals the parts covered by other intervals
#' @param x data frame with start_targetTZ, stop_targetTZ (and other columns)
#' @param cover data frame with start_targetTZ, stop_targetTZ
#' @return data frame with the uncovered parts of x
#' @noRd
.subtractIntervals = function(x, cover) {
  pieces = list()
  for (i in seq_len(nrow(x))) {
    parts = x[i, , drop = FALSE]
    for (j in seq_len(nrow(cover))) {
      cs = cover$start_targetTZ[j]
      ce = cover$stop_targetTZ[j]
      kept = list()
      for (k in seq_len(nrow(parts))) {
        p = parts[k, , drop = FALSE]
        if (cs >= p$stop_targetTZ || ce <= p$start_targetTZ) {
          kept[[length(kept) + 1]] = p
          next
        }
        if (cs > p$start_targetTZ) {
          before = p
          before$stop_targetTZ = cs
          kept[[length(kept) + 1]] = before
        }
        if (ce < p$stop_targetTZ) {
          after = p
          after$start_targetTZ = ce
          kept[[length(kept) + 1]] = after
        }
      }
      parts = if (length(kept) > 0) do.call(rbind, kept) else x[0, , drop = FALSE]
    }
    pieces[[length(pieces) + 1]] = parts
  }
  out = if (length(pieces) > 0) do.call(rbind, pieces) else x[0, , drop = FALSE]
  rownames(out) = NULL
  out
}

#' Run computeMTR(), computeDensity() or createVPTS() on a data package
#' @param fun the function to run
#' @param call the matched call of the function (with `dataPackage`)
#' @param env environment to evaluate the arguments in
#' @return the result of `fun` for a single campaign, or a named list with the
#' results per campaign
#' @noRd
.runOnDataPackage = function(fun, call, env) {
  args = lapply(as.list(call)[-1], eval, envir = env)
  for (arg in c("visibilityData", "blindTimes", "echoes", "protocolData")) {
    if (!is.null(args[[arg]])) {
      stop(paste0(
        "'", arg, "' cannot be combined with 'dataPackage': it comes from the data package.",
        if (arg == "visibilityData") " Additional manual blind times can be given with 'manualBlindTimes'."
      ), call. = FALSE)
    }
  }
  campaigns = .dataPackageCampaigns(args$dataPackage, args$campaignID, args$timeZone)
  results = lapply(campaigns, function(cmp) {
    if (length(campaigns) > 1) message("Campaign ", cmp$campaignID, ":")
    a = args
    a$dataPackage = NULL
    a$campaignID = NULL
    a$dbName = if (is.null(args$dbName) || length(campaigns) > 1) cmp$campaignID else args$dbName
    a$echoes = cmp$echoes
    a$protocolData = cmp$protocolData
    a$visibilityData = NULL
    a$timeZone = cmp$timeZone
    a$timeRange = args$timeRange %||% cmp$timeRange
    a$sunriseSunset = args$sunriseSunset %||% cmp$sunriseSunset
    if ("siteData" %in% names(formals(fun))) a$siteData = args$siteData %||% cmp$siteData
    a$blindTimes = if (is.null(args$manualBlindTimes)) {
      cmp$blindTimes
    } else {
      .addManualBlindTimes(cmp$blindTimes, args$manualBlindTimes, cmp$protocolData)
    }
    a$manualBlindTimes = NULL
    # computeObservationTime() links the blind times to the protocols itself
    a$blindTimes = a$blindTimes[, c("type", "start_targetTZ", "stop_targetTZ")]
    do.call(fun, a)
  })
  if (length(results) == 1) results[[1]] else results
}

#' Check that a directory is given when the blind times should be saved
#'
#' @param saveBlindTimes logical, whether the blind times are saved
#' @param blindTimesOutputDir directory to save the blind times to
#' @return `NULL`, invisibly. Stops if the directory is missing.
#' @noRd
.checkBlindTimesOutputDir = function(saveBlindTimes, blindTimesOutputDir) {
  if (isTRUE(saveBlindTimes) && is.null(blindTimesOutputDir)) {
    stop("Please set 'blindTimesOutputDir' to the directory where the blind times should be saved.",
      call. = FALSE
    )
  }
  invisible(NULL)
}
