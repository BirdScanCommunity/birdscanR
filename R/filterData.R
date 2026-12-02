#' @title filterData
#' @author Birgen Haest
#' @description With [filterData()] both the echo and protocol data can be
#' filtered based on several parameters. Give either the whole database extract
#' (`dbExtract`), or the echo and protocol data (`echoData`, `protocolData`).
#'
#' @param dbExtract named list with the database tables extracted by
#' [extractDbData()]. If given, its echo and protocol data are filtered and
#' the whole extract is returned with the filtered tables, so it can be used
#' directly by e.g. [createDataPackage()] and [computeMTR()]. Cannot be
#' combined with `echoData` and `protocolData`.
#' @param pulseTypeSelection character vector with the pulse types which should
#' be included in the subset. Options: “S”, “M”, “L” (short-, medium-, long-pulse).
#' Default is NULL: no filtering applied based on pulseType.
#' @param echoData `data.frame` with the echo data from the data list created
#' with [extractDbData()].
#' @param protocolData `data.frame` with the protocol data from the data list
#' created with [extractDbData()] or a subset of it created by [filterProtocolData()].
#' Echoes not detected during the listed protocols will be excluded.
#' @param rotationSelection numeric vector to select the operation modes with
#' and/or without antenna rotation. Options: 0, 1. (0 = no rotation, 1 = rotation).
#' Default is NULL: no filtering applied based on rotation mode.
#' @param timeRangeTargetTZ Character vector of length 2, with start and end of
#' time range, formatted as "%Y-%m-%d %H:%M". Echoes outside the time range will
#'  be excluded.
#' @param targetTimeZone "Etc/GMT0" String specifying the target time zone.
#' Default is "Etc/GMT0", or with `dbExtract` the target time zone of the
#' extract.
#' @param classSelection character string vector with the classes that should be
#' included.
#' @param classProbCutOff numeric cutoff value for class probabilities. Echoes
#' with a lower class probability will be excluded.
#' @param altitudeRange_AGL numeric vector of length 2 with start and end of the
#' altitude range. Echoes outside the altitude range will be excluded.
#' @param manualBlindTimes dataframe with the manual blind times created by the
#' function [loadManualBlindTimes()].
#' @param echoValidator logical, if set to TRUE, echoes labelled by the echo
#' validator as “non-bio scatterer” will be excluded. If set to FALSE, all
#' echoes are included.
#'
#' @return With `dbExtract`: the extract with the filtered `echoData` and
#' `protocolData`; the other tables are kept as they are. Without: a list with
#' the filtered `echoData` and `protocolData`, in the same format as provided.
#' Both contain `filtersApplied`, a list with the filter settings of each
#' filtering step (one element per call of [filterData()]; filtering a
#' filtered extract again adds a step). [createDataPackage()] stores them in
#' the package metadata.
#' @family filter functions
#' @export
#' @examples
#' \donttest{
#' # Load example data
#' # ===========================================================================
#' dbData = readRDS(system.file("extdata",
#'   "CH_Sempach_2024_SEP24_25_DataExtract.rds",
#'   package = "birdscanR"
#' ))
#'
#' # Set input settings for filtering of the data
#' # ===========================================================================
#' pulseLengthSelection = "S"
#' rotationSelection = 1
#' timeRangeData = c("2024-09-24 00:00", "2024-09-25 23:59")
#' targetTimeZone = "Etc/GMT0"
#' classSelection = c(
#'   "passerine_type", "wader_type", "swift_type",
#'   "large_bird", "unid_bird", "bird_flock"
#' )
#' classProbCutoff = NULL
#' altitudeRange = c(50, 1000)
#' cManualBlindTimes = NULL
#' useEchoValidator = FALSE
#'
#' # Filter the data
#' # ===========================================================================
#' filteredData = filterData(
#'   dbExtract          = dbData,
#'   pulseTypeSelection = pulseLengthSelection,
#'   rotationSelection  = rotationSelection,
#'   timeRangeTargetTZ  = timeRangeData,
#'   targetTimeZone     = targetTimeZone,
#'   classSelection     = classSelection,
#'   classProbCutOff    = classProbCutoff,
#'   altitudeRange_AGL  = altitudeRange,
#'   manualBlindTimes   = cManualBlindTimes,
#'   echoValidator      = useEchoValidator
#' )
#' filteredData$filtersApplied
#'
#' # Or filter only the echo and protocol data
#' # ===========================================================================
#' filteredTables = filterData(
#'   echoData          = dbData$echoData,
#'   protocolData      = dbData$protocolData,
#'   classSelection    = classSelection,
#'   altitudeRange_AGL = altitudeRange
#' )
#' }
#'
filterData = function(echoData = NULL,
                      protocolData = NULL,
                      pulseTypeSelection = NULL,
                      rotationSelection = NULL,
                      timeRangeTargetTZ = NULL,
                      targetTimeZone = "Etc/GMT0",
                      classSelection = NULL,
                      classProbCutOff = NULL,
                      altitudeRange_AGL = NULL,
                      manualBlindTimes = NULL,
                      echoValidator = FALSE,
                      dbExtract = NULL) {
  # Whole database extract as input
  # =============================================================================
  if (!is.null(dbExtract)) {
    if (!is.null(echoData) || !is.null(protocolData)) {
      stop("Give either 'dbExtract', or 'echoData' and 'protocolData', not both.")
    }
    if (!is.list(dbExtract) || !is.data.frame(dbExtract$echoData) || !is.data.frame(dbExtract$protocolData)) {
      stop("'dbExtract' must be a list created by extractDbData(), with 'echoData' and 'protocolData'.")
    }
    extractTZ = dbExtract$TimeZone$targetTimeZone
    if (!is.null(extractTZ)) {
      if (missing(targetTimeZone)) {
        targetTimeZone = extractTZ
      } else if (!identical(targetTimeZone, extractTZ)) {
        stop(paste0(
          "'targetTimeZone' (", targetTimeZone, ") differs from the target time zone of 'dbExtract' (",
          extractTZ, ")."
        ))
      }
    }
    echoData = dbExtract$echoData
    protocolData = dbExtract$protocolData
  }

  # Start filtering protocol data
  # =============================================================================
  message("Filtering protocol Data..")

  # Filter protocol data
  # =============================================================================
  protocolDataSubset = filterProtocolData(
    protocolData = protocolData,
    pulseTypeSelection = pulseTypeSelection,
    rotationSelection = rotationSelection
  )

  # Start filtering echo data
  # =============================================================================
  message("Filtering echo Data..")

  # Filter echo data
  # =============================================================================
  echoDataSubset = filterEchoData(
    echoData = echoData,
    timeRangeTargetTZ = timeRangeTargetTZ,
    targetTimeZone = targetTimeZone,
    protocolData = protocolDataSubset,
    classSelection = classSelection,
    classProbCutOff = classProbCutOff,
    altitudeRange_AGL = altitudeRange_AGL,
    manualBlindTimes = manualBlindTimes,
    echoValidator = echoValidator
  )

  # Filter settings of this step, added to those of earlier filtering
  # =============================================================================
  filtersApplied = list(
    pulseTypeSelection = pulseTypeSelection,
    rotationSelection  = rotationSelection,
    timeRangeTargetTZ  = timeRangeTargetTZ,
    targetTimeZone     = targetTimeZone,
    classSelection     = classSelection,
    classProbCutOff    = classProbCutOff,
    altitudeRange_AGL  = altitudeRange_AGL,
    manualBlindTimes   = !is.null(manualBlindTimes),
    echoValidator      = echoValidator
  )
  filtersApplied = c(.filterSteps(dbExtract$filtersApplied), list(filtersApplied))

  # Return the filtered protocol and echo data
  # =============================================================================
  if (!is.null(dbExtract)) {
    dbExtract$echoData = echoDataSubset
    dbExtract$protocolData = protocolDataSubset
    dbExtract$filtersApplied = filtersApplied
    return(dbExtract)
  }
  filteredData = list(
    echoData = echoDataSubset,
    protocolData = protocolDataSubset,
    filtersApplied = filtersApplied
  )
  return(filteredData)
}

#' Filter steps of a filtered database extract, as list of steps
#' @param x `filtersApplied` of a filtered extract: a list of steps, or the
#' settings of a single step (named list)
#' @return unnamed list with the settings of each step
#' @noRd
.filterSteps = function(x) {
  if (is.null(x) || length(x) == 0) {
    return(list())
  }
  if (!is.null(names(x))) {
    return(list(x))
  }
  x
}
