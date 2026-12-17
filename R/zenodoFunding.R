# Internal helpers for the funding (funders and awards) of Zenodo records
# ==============================================================================
# The funding is written with the records API of Zenodo: its deposit API only
# takes awards from Zenodo's own list, and it rejects the metadata of records
# that have other awards.

# Media type of the records API format that holds all funding information
.zenodoRecordFormat = "application/vnd.inveniordm.v1+json"

# ROR ID of the Swiss National Science Foundation
.snsfRor = "00yjd3n13"

#' Check the funding of metadata
#' @param funding list of funding entries, see the metadata template
#' @return character vector with problems; empty if none
#' @noRd
.checkFunding = function(funding) {
  if (is.null(funding) || length(funding) == 0) {
    return(character(0))
  }
  if (!is.list(funding) || !is.null(names(funding))) {
    return("'funding' must be a list of entries, each starting with '-' in the YAML file.")
  }
  isString = function(x) is.character(x) && length(x) == 1 && !is.na(x) && nzchar(x)
  problems = character(0)
  fields = c("funderName", "funderIdentifier", "awardNumber", "awardTitle", "awardURI")
  for (i in seq_along(funding)) {
    entry = funding[[i]]
    label = paste0("Funding ", i, if (is.list(entry) && isString(entry$funderName)) paste0(" (", entry$funderName, ")"))
    if (!is.list(entry) || (is.null(entry$funderName) && is.null(entry$funderIdentifier))) {
      problems = c(problems, paste0(label, ": 'funderName' or 'funderIdentifier' is required."))
      next
    }
    unknown = setdiff(names(entry), fields)
    if (length(unknown) > 0) {
      problems = c(problems, paste0(
        label, ": unknown field(s) ", paste(unknown, collapse = ", "),
        ". Allowed: ", paste(fields, collapse = ", "), "."
      ))
    }
    for (field in c("funderName", "awardTitle")) {
      if (!is.null(entry[[field]]) && !isString(entry[[field]])) {
        problems = c(problems, paste0(label, ": '", field, "' must be a single, non-empty string."))
      }
    }
    if (!is.null(entry$funderIdentifier) &&
      (!isString(entry$funderIdentifier) || !grepl("^https://ror\\.org/0[a-z0-9]{6}[0-9]{2}$", entry$funderIdentifier))) {
      problems = c(problems, paste0(label, ": 'funderIdentifier' must be a ROR URL (e.g. https://ror.org/00yjd3n13)."))
    }
    if (!is.null(entry$awardNumber) && !isString(entry$awardNumber) &&
      !(is.numeric(entry$awardNumber) && length(entry$awardNumber) == 1 && !is.na(entry$awardNumber))) {
      problems = c(problems, paste0(label, ": 'awardNumber' must be a single value."))
    }
    if (!is.null(entry$awardURI)) {
      if (!isString(entry$awardURI) || !grepl("^https?://[^[:space:]]+$", entry$awardURI)) {
        problems = c(problems, paste0(label, ": 'awardURI' must be a URL (https://...)."))
      }
      if (is.null(entry$awardNumber) && is.null(entry$awardTitle)) {
        problems = c(problems, paste0(label, ": 'awardURI' needs an 'awardNumber' or 'awardTitle'."))
      }
    }
  }
  problems
}

#' Funding with empty fields removed and award numbers as text
#' @param funding list of funding entries
#' @return list of funding entries, or NULL if there are none
#' @noRd
.cleanFunding = function(funding) {
  if (length(funding) == 0) {
    return(NULL)
  }
  lapply(unname(funding), function(entry) {
    entry = entry[!vapply(entry, is.null, logical(1))]
    if (is.numeric(entry$awardNumber)) {
      entry$awardNumber = format(entry$awardNumber, scientific = FALSE, trim = TRUE, digits = 15)
    }
    entry
  })
}

#' Get an entry of one of Zenodo's lists (funders or awards)
#' @return list, or NULL if the list has no such entry
#' @noRd
.zenodoVocabularyEntry = function(type, id, baseUrl, token) {
  tryCatch(
    .zenodoRequest(paste0(baseUrl, "/api/", type, "/", utils::URLencode(id, reserved = TRUE)), token),
    httr2_http_404 = function(e) NULL
  )
}

#' Convert funding to the format of the Zenodo records API
#' @description Funders and awards in Zenodo's own lists are linked by their
#' ID, so that Zenodo fills in the details. Others are added as given.
#' @param funding list of funding entries of the metadata
#' @param baseUrl base URL of Zenodo
#' @param token Zenodo token
#' @return list with `funding` (Zenodo format) and `labels` (one text per entry,
#' for messages)
#' @noRd
.zenodoFunding = function(funding, baseUrl, token) {
  labels = character(0)
  out = lapply(.cleanFunding(funding), function(entry) {
    # Funder
    # ==========================================================================
    ror = if (!is.null(entry$funderIdentifier)) sub("^https://ror\\.org/", "", entry$funderIdentifier)
    funder = if (!is.null(ror)) .zenodoVocabularyEntry("funders", ror, baseUrl, token)
    if (is.null(funder) && is.null(entry$funderName)) {
      stop(paste0(
        "Zenodo does not know the funder ", entry$funderIdentifier,
        ". Check the identifier, or give its 'funderName'."
      ), call. = FALSE)
    }
    if (is.null(funder) && !is.null(ror)) {
      warning(paste0(
        "Zenodo does not know the funder ", entry$funderIdentifier,
        "; it is added by name only: ", entry$funderName, "."
      ), call. = FALSE)
    }
    result = list(funder = if (is.null(funder)) list(name = entry$funderName) else list(id = ror))
    label = funder$name %||% entry$funderName

    # Award: from the list of Zenodo, or as given
    # ==========================================================================
    number = entry$awardNumber
    award = NULL
    if (!is.null(funder) && !is.null(number)) {
      # SNSF grants are listed without the prefix of the funding scheme
      candidates = unique(c(number, if (identical(ror, .snsfRor)) sub("^.*_", "", number)))
      for (candidate in candidates) {
        award = .zenodoVocabularyEntry("awards", paste0(ror, "::", candidate), baseUrl, token)
        if (!is.null(award)) break
      }
    }
    if (!is.null(award)) {
      result$award = list(id = award$id)
      label = paste0(label, ", ", award$number, " (award in Zenodo's list: ", award$title$en %||% unlist(award$title)[1], ")")
    } else if (!is.null(number) || !is.null(entry$awardTitle)) {
      result$award = list()
      if (!is.null(number)) result$award$number = number
      if (!is.null(entry$awardTitle)) result$award$title = list(en = entry$awardTitle)
      if (!is.null(entry$awardURI)) {
        isDoi = grepl("^https?://(dx\\.)?doi\\.org/10\\.", entry$awardURI)
        result$award$identifiers = list(list(
          scheme = if (isDoi) "doi" else "url",
          identifier = if (isDoi) sub("^https?://(dx\\.)?doi\\.org/", "", entry$awardURI) else entry$awardURI
        ))
      }
      label = paste0(label, ", ", paste(c(number, entry$awardTitle), collapse = " "), " (award not in Zenodo's list, added as given)")
    }
    labels <<- c(labels, label)
    result
  })
  list(funding = out %||% list(), labels = labels)
}

#' Get the funding of a Zenodo record
#' @param recordId record ID
#' @param draft logical. Read the draft (or open edit) instead of the published
#' record?
#' @return list with the funding in the format in which it can be sent back
#' @noRd
.getZenodoFunding = function(recordId, baseUrl, token, draft) {
  record = .zenodoRequest(
    paste0(baseUrl, "/api/records/", recordId, if (draft) "/draft"), token,
    accept = .zenodoRecordFormat
  )
  lapply(record$metadata$funding %||% list(), function(entry) {
    # Entries of Zenodo's lists are sent by ID only ([["id"]]: $id would also
    # match the 'identifiers' of other awards)
    lapply(entry, function(part) if (is.null(part[["id"]])) part else part["id"])
  })
}

#' Set the funding of a Zenodo draft (or of the open edit of a record)
#' @description The other metadata of the draft are sent back unchanged.
#' @param funding list in the format of the Zenodo records API
#' @noRd
.setZenodoFunding = function(recordId, funding, baseUrl, token) {
  draftUrl = paste0(baseUrl, "/api/records/", recordId, "/draft")
  draft = .zenodoRequest(draftUrl, token, accept = .zenodoRecordFormat)
  body = draft[intersect(c("access", "metadata", "custom_fields", "pids"), names(draft))]
  body$files = list(enabled = draft$files$enabled %||% TRUE)
  body$metadata$funding = funding
  # Zenodo returns the icon of a licence, but does not accept it
  body$metadata$rights = lapply(body$metadata$rights, function(r) if (is.null(r[["id"]])) r[names(r) != "icon"] else r["id"])
  if (length(body$metadata$rights) == 0) body$metadata$rights = NULL
  response = .zenodoRequest(draftUrl, token, method = "PUT", json = body, accept = .zenodoRecordFormat)

  # Zenodo saves a draft with invalid values, and reports them in the response
  # ============================================================================
  errors = Filter(function(e) grepl("^metadata\\.funding", e$field %||% ""), response$errors %||% list())
  if (length(errors) > 0) {
    stop(paste0(
      "Zenodo did not accept the funding: ",
      paste(vapply(errors, function(e) paste0(e$field, ": ", paste(unlist(e$messages), collapse = " ")), character(1)), collapse = "; ")
    ), call. = FALSE)
  }
  if (length(response$metadata$funding) != length(funding)) {
    stop("Zenodo did not save all funding entries.", call. = FALSE)
  }
  invisible(response)
}
