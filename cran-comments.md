## R CMD check results

0 errors | 0 warnings | 1 note

* The note lists URLs on orcid.org (403) and ror.org (429), and the ROR ID in DESCRIPTION. These sites limit automated requests; the links and the ID are valid in a browser.

## Downstream dependencies

There are currently no downstream dependencies for this package.

## Changes since last version

* New functions to create, validate, publish (on Zenodo), read, merge and cite standardised data packages of radar campaigns, and to write vertical profile time series.
* Functions no longer write to the working directory by default.
* Several bug fixes; see NEWS.md.

## Notes for the reviewer

* Functions that need a radar database, a Zenodo account or an interactive session have examples in \dontrun{}; the Zenodo functions are tested with mocked responses, so the tests do not use the internet.
