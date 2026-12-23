# Internal helpers for the Zenodo REST API, shared by the functions that upload,
# update and read MR1 data packages on Zenodo.

#' Check that httr2 is installed
#' @noRd
.checkHttr2 = function() {
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("The package 'httr2' is required for Zenodo. Install it with install.packages(\"httr2\").")
  }
  invisible(TRUE)
}

#' Base URL of Zenodo or the Zenodo sandbox
#' @noRd
.zenodoBaseUrl = function(sandbox) {
  if (sandbox) "https://sandbox.zenodo.org" else "https://zenodo.org"
}

#' Correct a DOI reserved on the Zenodo sandbox
#' @description The Zenodo sandbox reports reserved DOIs with the prefix of
#' Zenodo (10.5281), but registers them with its test prefix (10.5072).
#' @param doi reserved DOI, or NULL
#' @param sandbox logical
#' @return DOI, or NULL
#' @noRd
.zenodoReservedDoi = function(doi, sandbox) {
  if (is.null(doi) || !sandbox) {
    return(doi)
  }
  sub("^10\\.5281/", "10.5072/", doi)
}

#' Get the Zenodo token from the argument or the environment
#' @noRd
.zenodoToken = function(token, sandbox) {
  if (is.null(token)) {
    token = Sys.getenv(if (sandbox) "ZENODO_SANDBOX_TOKEN" else "ZENODO_TOKEN")
  }
  if (!is.character(token) || length(token) != 1 || !nzchar(token)) {
    stop(paste0(
      "No Zenodo token found. Create a personal access token on ",
      if (sandbox) "sandbox.zenodo.org" else "zenodo.org",
      " and store it in the environment variable ",
      if (sandbox) "ZENODO_SANDBOX_TOKEN" else "ZENODO_TOKEN",
      " (e.g. in your .Renviron file)."
    ))
  }
  token
}

#' Perform a request to Zenodo, and try again after passing errors
#' @description Passing errors are 'too many requests' (429), and for requests
#' that can safely be repeated (GET, PUT) also connection failures and server
#' errors (500, 502, 503, 504). Other requests are not repeated after these
#' errors, because Zenodo may have carried them out already (e.g. created a
#' record). Between the tries, the time asked for by Zenodo (`Retry-After`) or
#' else an increasing time is waited.
#' @param req httr2 request
#' @param path path to save the response body to, or NULL
#' @param waits seconds to wait before each new try
#' @param maxWait if Zenodo asks to wait longer (seconds), do not try again
#' @return httr2 response
#' @noRd
.zenodoPerform = function(req, path = NULL, waits = c(2, 10, 30), maxWait = 300) {
  repeatable = (req$method %||% "GET") %in% c("GET", "PUT")
  for (i in seq_len(length(waits) + 1)) {
    result = tryCatch(httr2::req_perform(req, path = path), httr2_error = function(e) e)
    if (!inherits(result, "error")) {
      return(result)
    }
    status = if (inherits(result, "httr2_http")) result$status else NA
    passing = identical(as.integer(status), 429L) ||
      (repeatable && (inherits(result, "httr2_failure") || status %in% c(500, 502, 503, 504)))
    wait = if (i <= length(waits)) waits[i] else Inf
    retryAfter = if (!is.na(status)) httr2::resp_retry_after(result$resp) else NA
    if (!is.na(retryAfter)) wait = max(wait, retryAfter)
    if (!passing || wait > maxWait) stop(result)
    message(paste0(
      "Zenodo request failed (", if (is.na(status)) "no connection" else paste("HTTP", status),
      "); trying again in ", ceiling(wait), " s (", i, " of ", length(waits), ")."
    ))
    .zenodoWait(wait)
  }
}

#' Wait before a new try (separate function, so tests do not have to wait)
#' @noRd
.zenodoWait = function(seconds) Sys.sleep(seconds)

#' Send a request to the Zenodo REST API
#' @param url request URL
#' @param token Zenodo personal access token, or NULL for anonymous requests
#' (public records only)
#' @param method HTTP method
#' @param json list sent as JSON body, or NULL
#' @param file path of a file sent as body, or NULL
#' @param accept media type of the response, or NULL for the default of Zenodo
#' @return parsed JSON response (list)
#' @noRd
.zenodoRequest = function(url, token, method = "GET", json = NULL, file = NULL, accept = NULL) {
  req = httr2::request(url)
  if (!is.null(token)) req = httr2::req_auth_bearer_token(req, token)
  req = httr2::req_method(req, method)
  req = httr2::req_user_agent(req, paste0("birdscanR/", utils::packageVersion("birdscanR")))
  if (!is.null(accept)) req = httr2::req_headers(req, Accept = accept)
  if (!is.null(json)) req = httr2::req_body_json(req, json, auto_unbox = TRUE, null = "null", digits = NA)
  if (!is.null(file)) req = httr2::req_body_file(req, file, type = "application/octet-stream")
  req = httr2::req_error(req, body = function(resp) .zenodoErrorMessage(resp))
  resp = .zenodoPerform(req)
  if (!httr2::resp_has_body(resp) || length(httr2::resp_body_raw(resp)) == 0) {
    return(list())
  }
  httr2::resp_body_json(resp)
}

#' Get the Zenodo token for reading, if any
#' @description Public records can be read without token; a token gives
#' access to restricted files of your own records.
#' @return token, or NULL
#' @noRd
.zenodoReadToken = function(token, sandbox) {
  if (is.null(token)) {
    token = Sys.getenv(if (sandbox) "ZENODO_SANDBOX_TOKEN" else "ZENODO_TOKEN")
  }
  if (is.character(token) && length(token) == 1 && nzchar(token)) token else NULL
}

#' MD5 checksum as listed by Zenodo, without the prefix "md5:"
#' @param checksum checksum, or NULL
#' @return checksum, or NULL if there is none
#' @noRd
.zenodoMd5 = function(checksum) {
  if (is.null(checksum) || !grepl("^(md5:)?[0-9a-f]{32}$", checksum)) NULL else sub("^md5:", "", checksum)
}

#' Does a local file exist with this checksum?
#' @param path local file path
#' @param checksum checksum as listed by Zenodo, or NULL (gives FALSE)
#' @return logical
#' @noRd
.hasZenodoChecksum = function(path, checksum) {
  md5 = .zenodoMd5(checksum)
  !is.null(md5) && file.exists(path) && identical(unname(tools::md5sum(path)), md5)
}

#' Download a file from Zenodo
#' @description The file is downloaded under a temporary name in the same
#' folder, and only gets its own name when it is complete, so an interrupted
#' download never leaves a partial file and never replaces an existing file.
#' @param url download URL (`links$self` of a record file)
#' @param token Zenodo token, or NULL
#' @param path local file path
#' @param checksum checksum of the file as listed by Zenodo, or NULL to skip
#' the check
#' @noRd
.zenodoDownload = function(url, token, path, checksum = NULL) {
  req = httr2::request(url)
  if (!is.null(token)) req = httr2::req_auth_bearer_token(req, token)
  req = httr2::req_user_agent(req, paste0("birdscanR/", utils::packageVersion("birdscanR")))
  req = httr2::req_error(req, body = function(resp) .zenodoErrorMessage(resp))
  partPath = paste0(path, ".part")
  on.exit(unlink(partPath), add = TRUE)
  .zenodoPerform(req, path = partPath)
  if (!is.null(.zenodoMd5(checksum)) && !.hasZenodoChecksum(partPath, checksum)) {
    stop("the downloaded file is incomplete or damaged (its checksum differs from the one on Zenodo). Try again.", call. = FALSE)
  }
  if (!file.rename(partPath, path)) {
    stop(paste0("the downloaded file could not be saved as ", path, ". Is it open in another program?"), call. = FALSE)
  }
  invisible(path)
}

#' Extract the error message(s) from a Zenodo API response
#' @noRd
.zenodoErrorMessage = function(resp) {
  body = tryCatch(httr2::resp_body_json(resp), error = function(e) NULL)
  if (is.null(body)) {
    return(NULL)
  }
  details = vapply(body$errors %||% list(), function(e) {
    paste0(e$field %||% "", if (!is.null(e$field)) ": ", paste(unlist(e$message %||% e$messages), collapse = " "))
  }, character(1))
  c(body$message, details)
}

#' Get the Zenodo record ID from a DOI, DOI URL, Zenodo URL or record ID
#' @param x e.g. "https://doi.org/10.5281/zenodo.123", "10.5281/zenodo.123",
#' "https://zenodo.org/records/123" or 123
#' @return record ID (integer)
#' @noRd
.zenodoRecordId = function(x) {
  if (is.numeric(x) && length(x) == 1 && !is.na(x)) {
    return(as.integer(x))
  }
  if (!is.character(x) || length(x) != 1) {
    stop("A Zenodo DOI or record ID must be a single value.")
  }
  if (grepl("^[0-9]+$", x)) {
    return(as.integer(x))
  }
  id = regmatches(x, regexec("zenodo\\.([0-9]+)$|zenodo\\.org/(?:records|record|deposit|uploads)/([0-9]+)", x, perl = TRUE))[[1]]
  if (length(id) == 0) {
    stop(paste0("Not a Zenodo DOI or record ID: ", x))
  }
  as.integer(id[nzchar(id)][2])
}

#' Is x a Zenodo DOI, Zenodo URL or record ID?
#' @noRd
.isZenodoId = function(x) {
  !is.null(x) && !inherits(tryCatch(.zenodoRecordId(x), error = function(e) e), "error")
}

#' Get the record ID of the latest published version of a Zenodo record
#' @description Works with the DOI or record ID of any version, and with the
#' concept DOI or record ID. If the record is not published (yet), the record ID
#' itself is returned.
#' @noRd
.zenodoLatestRecordId = function(x, baseUrl, token) {
  recordId = .zenodoRecordId(x)
  latest = tryCatch(
    .zenodoRequest(paste0(baseUrl, "/api/records/", recordId, "/versions/latest"), token),
    error = function(e) NULL
  )
  if (is.null(latest$id)) recordId else as.integer(latest$id)
}

#' Convert related identifiers to Zenodo notation
#' @param relatedIdentifiers list of lists with `relationType` (DataCite, e.g.
#' "IsPartOf") and `relatedIdentifier`, or a data frame with these columns
#' @return list of lists with `identifier` and `relation` (e.g. "isPartOf")
#' @noRd
.zenodoRelatedIdentifiers = function(relatedIdentifiers) {
  if (is.data.frame(relatedIdentifiers)) {
    relatedIdentifiers = lapply(seq_len(nrow(relatedIdentifiers)), function(i) as.list(relatedIdentifiers[i, , drop = FALSE]))
  }
  lapply(relatedIdentifiers, function(ri) {
    relation = as.character(ri$relationType)
    list(
      identifier = as.character(ri$relatedIdentifier),
      relation = paste0(tolower(substr(relation, 1, 1)), substring(relation, 2))
    )
  })
}

#' Key to compare related identifiers, ignoring case and DOI URL prefixes
#' @noRd
.relatedIdentifierKey = function(ri) {
  identifier = sub("^https?://(dx\\.)?doi\\.org/", "", ri$identifier %||% "")
  paste(tolower(ri$relation %||% ""), tolower(identifier))
}

#' Merge Zenodo related identifiers
#' @description Returns `current`, followed by the entries of `additional` that
#' are not in `current` yet.
#' @noRd
.mergeZenodoRelatedIdentifiers = function(current, additional) {
  current = current %||% list()
  keys = vapply(current, .relatedIdentifierKey, character(1))
  for (ri in additional %||% list()) {
    key = .relatedIdentifierKey(ri)
    if (!key %in% keys) {
      current[[length(current) + 1]] = ri
      keys = c(keys, key)
    }
  }
  current
}
