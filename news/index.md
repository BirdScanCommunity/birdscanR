# Changelog

## birdscanR (development version)

- Breaking change: birdscanR now requires R \>= 4.2.0 (was R \>= 4.1.0),
  because current versions of its dependency ggplot2 no longer support R
  4.1.
- New functionality:
  [`filterSpeedFeature37()`](https://birdscancommunity.github.io/birdscanR/reference/filterSpeedFeature37.md)
  was added to filter unreasonable speed values created for animals
  flying through the radar beam for too short a time
  ([\#50](https://github.com/BirdScanCommunity/birdscanR/issues/50)).
- New functionality:
  [`createVPTS()`](https://birdscancommunity.github.io/birdscanR/reference/createVPTS.md)
  was added to create vpts csv output files in line with the ALOFT
  standard
  ([\#52](https://github.com/BirdScanCommunity/birdscanR/issues/52)).
- New functionality: the functions
  [`getCollectionTable()`](https://birdscancommunity.github.io/birdscanR/reference/getCollectionTable.md)
  and
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  now include an additional optional parameter `timeInterval` for when
  you want to limit the data being retrieved from the collection table
  ([\#49](https://github.com/BirdScanCommunity/birdscanR/issues/49)).
- New functionality:
  [`getEchoFeatures()`](https://birdscancommunity.github.io/birdscanR/reference/getEchoFeatures.md)
  now includes an additional optional parameter `echoSubset` for when
  you want to limit the data being retrieved from the
  `echo_rffeature_map` table to a certain subset of echoes only. In the
  function `extractDBData()`, the default is now to not extract the full
  `echo_rffeature_map` table anymore, but only for the echoes included
  in the `collection` table (which can now be subset based on a time
  interval). This improves performance for very large databases ([commit
  78988c5](https://github.com/BirdScanCommunity/birdscanR/commit/78988c56f4d3b6849801f9f8afc6dd46b84b6a3d)).
- New functionality: Added a function to create a list of time ranges
  that can then be used for plotting
  ([\#78](https://github.com/BirdScanCommunity/birdscanR/issues/78)).
- New functionality:
  [`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md)
  was added to create a standardised MR1 data package of a radar
  campaign
  ([\#44](https://github.com/BirdScanCommunity/birdscanR/issues/44)),
  following the Frictionless Data Package standard, for publication on
  Zenodo. The package holds the echo, protocol, blind time,
  sunrise/sunset and site data, with a schema per table (column types,
  descriptions, units, primary and foreign keys) and package-level
  metadata (title, owner, licence, embargo, contributors with ORCID and
  DataCite roles, related identifiers, suggested citation, spatial and
  temporal coverage, applied filters and provenance).
- New functionality:
  [`createDataPackageMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackageMetadataTemplate.md)
  was added to write a YAML template for the package-level metadata used
  by
  [`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md).
- New functionality:
  [`validateDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/validateDataPackage.md)
  was added to check an MR1 data package, as object or on disk, before
  publication: package metadata, presence and readability of the
  resources, required columns, column names and types against the
  schema, primary and foreign keys, and plausibility of the content
  (start before stop times, echoes within their measurement period and
  the temporal coverage, site coordinates).
- New functionality:
  [`uploadDataPackageToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadDataPackageToZenodo.md)
  was added to upload a validated MR1 data package as a draft record to
  Zenodo (or the Zenodo sandbox), with a reserved DOI that is written
  into the package, and with the Zenodo metadata (creators, contributor
  roles, licence, embargo, keywords, related identifiers, location,
  period, BirdScan MR1 community) taken from `datapackage.json`
  ([\#59](https://github.com/BirdScanCommunity/birdscanR/issues/59)). It
  requires the suggested package `httr2`. The record is never published
  by the function.
- Improved functionality:
  [`createDataPackageMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackageMetadataTemplate.md)
  now includes the optional field `id` for the DOI of the dataset.
- New functionality:
  [`uploadDataPackageToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadDataPackageToZenodo.md)
  now creates a draft of a new version of an existing Zenodo record when
  the data package has the DOI of that record as `id` (new argument
  `newVersion`). The files of the previous version are replaced, and its
  related identifiers (e.g. links to collections) are kept.
- New functionality:
  [`addZenodoRelatedIdentifiers()`](https://birdscancommunity.github.io/birdscanR/reference/addZenodoRelatedIdentifiers.md)
  was added to add related identifiers (e.g. `IsPartOf` links to
  collections) to the metadata of a Zenodo record without creating a new
  version. The edit is published only with `publish = TRUE`.
- New functionality:
  [`uploadCollectionToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadCollectionToZenodo.md)
  was added to create a citable collection record on Zenodo, as a draft
  with a reserved DOI, that groups published records: an owner
  collection groups the MR1 data packages (campaigns) of one owner, the
  community collection groups the owner collections. The collection
  links to the concept DOI of each member (`HasPart`), holds a member
  list (`members.csv`), and adds an `IsPartOf` link to each member (not
  published). New versions follow the updated member list.
  [`createCollectionMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createCollectionMetadataTemplate.md)
  writes the YAML template for the collection metadata.
- New functionality:
  [`linkCollectionMembers()`](https://birdscancommunity.github.io/birdscanR/reference/linkCollectionMembers.md)
  was added to add (and publish) the `IsPartOf` links from the members
  of a collection to the collection, e.g. after publishing the
  collection.
- New functionality:
  [`readDataPackageFromZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/readDataPackageFromZenodo.md)
  was added to download MR1 data packages from Zenodo and read them as
  Frictionless Data Packages
  ([\#60](https://github.com/BirdScanCommunity/birdscanR/issues/60)). It
  takes DOIs of data packages and/or collections (all members are read),
  skips records under embargo with a warning, does not download files
  again that are already present, and stores the Zenodo DOI, version and
  collections of each package. Several packages are merged by default
  (`merge = TRUE`), or returned as a list.
- New functionality:
  [`mergeDataPackages()`](https://birdscancommunity.github.io/birdscanR/reference/mergeDataPackages.md)
  was added to merge MR1 data packages of several campaigns into one,
  with a `campaignID` column in each resource and keys that include the
  campaign.
- New functionality:
  [`citeDataPackages()`](https://birdscancommunity.github.io/birdscanR/reference/citeDataPackages.md)
  was added to give the references for the MR1 data packages used,
  following the citation rule of the BirdScan MR1 community: up to 3
  packages are cited themselves, more than 3 through their owner
  collections, and more than 3 owner collections through the community
  collection. References are given as text and as BibTeX
  ([`toBibtex()`](https://rdrr.io/r/utils/toLatex.html)).
- New functionality:
  [`createDataPackageMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackageMetadataTemplate.md)
  can now fill in the template with the values derived from the data
  (new arguments `dbExtract` and `countryCode`): campaign ID, title,
  description and owner.
  [`checkDataPackageMetadata()`](https://birdscancommunity.github.io/birdscanR/reference/checkDataPackageMetadata.md)
  was added to check a metadata file (of a data package or a collection)
  before it is used, and to list all problems at once.
- New functionality:
  [`editDataPackageMetadata()`](https://birdscancommunity.github.io/birdscanR/reference/editDataPackageMetadata.md)
  was added to fill in (or correct) the metadata of a data package in a
  form in the web browser, instead of editing the YAML file. The form
  shows what is still missing or wrong while you type and saves the YAML
  file. It requires the suggested package `shiny`.
- New functionality:
  [`computeMTR()`](https://birdscancommunity.github.io/birdscanR/reference/computeMTR.md),
  [`computeDensity()`](https://birdscancommunity.github.io/birdscanR/reference/computeDensity.md)
  and
  [`createVPTS()`](https://birdscancommunity.github.io/birdscanR/reference/createVPTS.md)
  now take an MR1 data package as input (new argument `dataPackage`,
  e.g. a package read with
  [`readDataPackageFromZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/readDataPackageFromZenodo.md)
  or the path of a package folder). The echoes, protocols, blind times,
  site and time zone come from the package, and the sunrise/sunset times
  are computed from the site coordinates. A merged package is computed
  per campaign (argument `campaignID` to select campaigns). Additional
  manual blind times can be added to those of the package with
  `manualBlindTimes`. The new argument `blindTimes` takes blind times
  that were already merged, e.g. saved with `saveBlindTimes = TRUE`.
- Bug fix:
  [`computeMTR()`](https://birdscancommunity.github.io/birdscanR/reference/computeMTR.md),
  [`computeDensity()`](https://birdscancommunity.github.io/birdscanR/reference/computeDensity.md)
  and
  [`createVPTS()`](https://birdscancommunity.github.io/birdscanR/reference/createVPTS.md)
  dropped the last day of the requested time range, because the time
  bins ended at the start of the day 2 days before the last
  sunrise/sunset date instead of at its end (the sunrise/sunset data of
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  run until 2 days after the data). The whole time range is now
  computed, also for existing database extracts.
- Improved functionality:
  [`addZenodoRelatedIdentifiers()`](https://birdscancommunity.github.io/birdscanR/reference/addZenodoRelatedIdentifiers.md)
  with `publish = TRUE` now also publishes an open edit that already has
  the related identifiers.
- Improved functionality:
  [`filterData()`](https://birdscancommunity.github.io/birdscanR/reference/filterData.md)
  has a new argument `dbExtract`: it filters the echo and protocol data
  of a whole
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  extract and returns the extract with all its other tables (site,
  visibility, sunrise/sunset, time zones), ready for
  [`computeMTR()`](https://birdscancommunity.github.io/birdscanR/reference/computeMTR.md)
  and
  [`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md).
  [`filterData()`](https://birdscancommunity.github.io/birdscanR/reference/filterData.md)
  now also returns `filtersApplied`, the filter settings of each
  filtering step, which
  [`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md)
  stores in the package metadata (`mr1dp:filterParameters$filterData`).
  The vignette uses `filterData(dbExtract = ...)` instead of rebuilding
  the list by hand.
- Bug fix: on the Zenodo sandbox,
  [`uploadDataPackageToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadDataPackageToZenodo.md)
  wrote the reserved DOI with the prefix of Zenodo (10.5281) into the
  data package, while the sandbox registers it with its test prefix
  (10.5072). Reserved sandbox DOIs now get the 10.5072 prefix.
- Improved functionality:
  [`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md)
  now only includes blind times that overlap a selected measurement
  period (protocol); before, blind times of protocols that were filtered
  out (e.g. by `pulseTypeSelection`) were included without `protocolID`.
- Improved documentation: new vignette ‘Create and publish an MR1 data
  package’, including how to read, merge and cite data packages from
  Zenodo
  ([\#62](https://github.com/BirdScanCommunity/birdscanR/issues/62)).
- Changed sample data: the example manual blind times
  (`data(manualBlindTimes)`) now fall within the period of the sample
  data extract (Sempach, 24-25 September 2024), so they can be used
  together in examples.
- Simplification: all `get` functions do not require the `dbDriverChar`
  argument
  ([\#72](https://github.com/BirdScanCommunity/birdscanR/issues/72)).
- Improved functionality: For
  [`getEchoFeatures()`](https://birdscancommunity.github.io/birdscanR/reference/getEchoFeatures.md)
  and
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md),
  `listOfRfFeaturesToExtract` can now also be set to ‘all’ to extract
  all features
  ([\#85](https://github.com/BirdScanCommunity/birdscanR/issues/85)).
- Improved documentation: README
  ([\#66](https://github.com/BirdScanCommunity/birdscanR/issues/66)),
  pkgdown website
  ([\#67](https://github.com/BirdScanCommunity/birdscanR/issues/67)),
  styling
  ([\#70](https://github.com/BirdScanCommunity/birdscanR/issues/70) and
  [\#74](https://github.com/BirdScanCommunity/birdscanR/issues/74)),
  updated ‘Getting Started’ vignette
  ([\#77](https://github.com/BirdScanCommunity/birdscanR/issues/77)) and
  additional vignette on extracting specific tables from the ‘Birdscan
  MR1’ ‘SQL’ database
  ([\#80](https://github.com/BirdScanCommunity/birdscanR/issues/80)).
- Improved collaboration: Contributing guide, Code of conduct and
  license
  ([\#66](https://github.com/BirdScanCommunity/birdscanR/issues/66)),
  GitHub actions for R CMD check, pkgdown and styler
  ([\#67](https://github.com/BirdScanCommunity/birdscanR/issues/67)).
- Bug Fix: Connections to postgreSQL servers were not working anymore.
  Fixed, and made database connection code cleaner by using a separate
  function
  [`dbConnectBirdscanSQL()`](https://birdscancommunity.github.io/birdscanR/reference/dbConnectBirdscanSQL.md)
  and file ([commit
  337a6be](https://github.com/BirdScanCommunity/birdscanR/commit/337a6be473178eb9f35d545e1c7bb164ad951f76)).
- Bug Fix:
  [`mergeVisibilityAndManualBlindTimes()`](https://birdscancommunity.github.io/birdscanR/reference/mergeVisibilityAndManualBlindTimes.md)
  warned about overlapping manual blind times whenever more than one
  manual blind time was given, also when they did not overlap.
- Bug Fix: the documentation of
  [`loadManualBlindTimes()`](https://birdscancommunity.github.io/birdscanR/reference/loadManualBlindTimes.md)
  suggested writing the example blind times with
  [`write.csv()`](https://rdrr.io/r/utils/write.table.html), which adds
  a header row that is then read as a blind time.
- Some smaller bug fixes:
  ([\#63](https://github.com/BirdScanCommunity/birdscanR/issues/63),
  [commit
  41288aa](https://github.com/BirdScanCommunity/birdscanR/commit/41288aa18898c95958372c5668f942b8ea9626a8)).
- New functionality: the metadata of data packages and collections can
  now include `funding` (funders and awards). It is checked, can be
  filled in with
  [`editDataPackageMetadata()`](https://birdscancommunity.github.io/birdscanR/reference/editDataPackageMetadata.md),
  is written to `datapackage.json`, combined by
  [`mergeDataPackages()`](https://birdscancommunity.github.io/birdscanR/reference/mergeDataPackages.md),
  and added to the Zenodo record by
  [`uploadDataPackageToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadDataPackageToZenodo.md)
  and
  [`uploadCollectionToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadCollectionToZenodo.md).
  Awards in Zenodo’s own list (e.g. of the European Commission and the
  Swiss National Science Foundation) are linked to it; others are added
  as given.
- Bug fix:
  [`addZenodoRelatedIdentifiers()`](https://birdscancommunity.github.io/birdscanR/reference/addZenodoRelatedIdentifiers.md)
  and new versions of records now keep the funding of a Zenodo record.
  Before, funders without an award were lost, and records with an award
  that is not in Zenodo’s own list could not be updated.
- Bug fix:
  [`mergeVisibilityAndManualBlindTimes()`](https://birdscancommunity.github.io/birdscanR/reference/mergeVisibilityAndManualBlindTimes.md)
  gave the whole first blind time of a protocol the type
  `protocolChange`, instead of only its block time (60 s), when that
  blind time was longer than 65 seconds and the protocol was not in
  `protocolData` (e.g. filtered out by pulse type). Manual blind times
  could then not replace the rest of it.
- Improved functionality: uploads to and downloads from Zenodo are tried
  again (up to 3 times) when the connection is lost or Zenodo is briefly
  not available.
  [`uploadDataPackageToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadDataPackageToZenodo.md)
  has a new argument `resume` to finish the draft of an interrupted
  upload, without uploading files again that are already in it.
  [`readDataPackageFromZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/readDataPackageFromZenodo.md)
  checks the checksum of each downloaded file, and an interrupted
  download no longer leaves a partial file or removes an existing one.
- Improved functionality:
  [`createDataPackageMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackageMetadataTemplate.md)
  and
  [`editDataPackageMetadata()`](https://birdscancommunity.github.io/birdscanR/reference/editDataPackageMetadata.md)
  no longer repeat the country in the suggested campaign ID and title
  when the site name starts with it (e.g. `LV_Pape_2025` instead of
  `LV_LVPape_2025`), and leave out a year with at most 7 days of the
  campaign (e.g. `2024` instead of `2024-2025`).

## birdscanR 0.3.0

CRAN release: 2024-07-05

- New functionality: the function
  [`computeDensity()`](https://birdscancommunity.github.io/birdscanR/reference/computeDensity.md)
  was added to calculate the density (expressed as \#objects / km3).
  Note that this function only works for Birdscan MR1 database versions
  \>= 1.7.0.4 as the variable feature37.speed is required for the
  density calculation
  ([\#40](https://github.com/BirdScanCommunity/birdscanR/issues/40)).
- New functionality: the function
  [`getBatClassification()`](https://birdscancommunity.github.io/birdscanR/reference/getBatClassification.md)
  was added to get the data from the MR1 SQL tables `bat_classification`
  and `bat_class_probability`. The function
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  was updated to also extract the bat classification results using the
  prior function
  ([\#36](https://github.com/BirdScanCommunity/birdscanR/issues/36)).
- New functionality: the function
  [`reclassToBats()`](https://birdscancommunity.github.io/birdscanR/reference/reclassToBats.md)
  was added to change the class of the echoes to `bat` for those having
  a classification probability higher than a specified threshold
  ([\#36](https://github.com/BirdScanCommunity/birdscanR/issues/36)).
- New functionality: the `feature37.speed` from the new Birdscan
  software v 1.7 is now also being extracted when calling the function
  [`getCollectionTable()`](https://birdscancommunity.github.io/birdscanR/reference/getCollectionTable.md)
  ([\#39](https://github.com/BirdScanCommunity/birdscanR/issues/39)).
- Bug fix: conditional
  `if (exists("mtrDayNight", envir = environment()))` caused bug in
  [`computeMTR()`](https://birdscancommunity.github.io/birdscanR/reference/computeMTR.md)
  function when variable was already defined in a user script (i.e.,
  outside of the package). This has been fixed
  ([\#38](https://github.com/BirdScanCommunity/birdscanR/issues/38)).

## birdscanR 0.2.0

CRAN release: 2023-10-06

- New functionality: add sample classification into crepuscularMorning,
  day, crepuscularNight, and night when extracting data.
- New functionality: enable mtr calculation for day, crepuscule, and
  night instead of merely day/night only (both options available now).
- Bug fixes: small bug fixes in the two plotting functions.
- Bug fix: sunrisesunset information was being deleted for locations at
  higher latitudes because of the lack of the sunrising or setting. This
  has been fixed.
- Dependency fix: maptools package is retiring; Moved to suntools
  package which has the same functionality for twilight calculations
  ([\#34](https://github.com/BirdScanCommunity/birdscanR/issues/34)).

## birdscanR 0.1.1

- Add a `NEWS.md` file to track changes to the package.
