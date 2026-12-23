# Changelog

## birdscanR 0.4.0

This release adds standardised, citable data packages of ‘Birdscan MR1’
radar campaigns: create and validate them, publish them on Zenodo, read
and merge published ones, and compute migration traffic rates, densities
and vertical profiles directly from them. See the new vignette ‘Create
and publish an MR1 data package’.

### Breaking changes

- birdscanR now requires R \>= 4.2.0, because current versions of its
  dependency ggplot2 no longer support older versions.
- [`computeMTR()`](https://birdscancommunity.github.io/birdscanR/reference/computeMTR.md)
  and
  [`computeDensity()`](https://birdscancommunity.github.io/birdscanR/reference/computeDensity.md)
  no longer save blind times to the working directory by default. With
  `saveBlindTimes = TRUE`, `blindTimesOutputDir` must now be given.
- [`reclassToBats()`](https://birdscancommunity.github.io/birdscanR/reference/reclassToBats.md):
  the argument `batClassProbabilitiesAndMtrFactors` was renamed to
  `batProbabilitiesAndMtrFactors`, the name of the table in the output
  of
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md).
- [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  has the new arguments `dbPort` and `timeInterval`, which are not at
  the end of the argument list. Calls that give the later arguments by
  position instead of by name need to be updated.
- [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  now extracts the additional echo features only for the echoes in the
  `collection` table, and no longer the full `echo_rffeature_map` table.
  This is much faster for very large databases ([commit
  78988c5](https://github.com/BirdScanCommunity/birdscanR/commit/78988c56f4d3b6849801f9f8afc6dd46b84b6a3d)).
- The argument `dbDriverChar` of all `get` functions is deprecated, as
  it is no longer needed
  ([\#72](https://github.com/BirdScanCommunity/birdscanR/issues/72)).

### New: MR1 data packages

- [`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md)
  creates a standardised MR1 data package of a radar campaign, following
  the Frictionless Data Package standard
  ([\#44](https://github.com/BirdScanCommunity/birdscanR/issues/44)). It
  holds the echo, protocol, blind time, sunrise/sunset and site data,
  with a schema per table (column types, descriptions, units, primary
  and foreign keys) and package-level metadata (title, owner, licence,
  embargo, contributors, funding, related identifiers, suggested
  citation, spatial and temporal coverage, and applied filters).
- [`createDataPackageMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackageMetadataTemplate.md)
  writes a YAML template for the metadata, filled in with the values
  that can be derived from the data.
  [`editDataPackageMetadata()`](https://birdscancommunity.github.io/birdscanR/reference/editDataPackageMetadata.md)
  opens a form in the web browser to fill in the metadata (requires the
  suggested package shiny), and
  [`checkDataPackageMetadata()`](https://birdscancommunity.github.io/birdscanR/reference/checkDataPackageMetadata.md)
  lists all problems in a metadata file at once.
- [`validateDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/validateDataPackage.md)
  checks a data package before publication: metadata, files, columns,
  types, keys, and plausibility of the content.
- [`uploadDataPackageToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadDataPackageToZenodo.md)
  uploads a data package to Zenodo (or the Zenodo sandbox) as a draft
  with a reserved DOI, or as a new version of an existing record
  ([\#59](https://github.com/BirdScanCommunity/birdscanR/issues/59)). It
  never publishes the record. Uploads are tried again when the
  connection is lost, and an interrupted upload can be finished with
  `resume = TRUE`. The Zenodo functions require the suggested package
  httr2.
- [`uploadCollectionToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadCollectionToZenodo.md)
  creates a citable collection record on Zenodo that groups published
  data packages, with
  [`createCollectionMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createCollectionMetadataTemplate.md)
  for its metadata.
  [`linkCollectionMembers()`](https://birdscancommunity.github.io/birdscanR/reference/linkCollectionMembers.md)
  and
  [`addZenodoRelatedIdentifiers()`](https://birdscancommunity.github.io/birdscanR/reference/addZenodoRelatedIdentifiers.md)
  add the links between records.
- [`readDataPackageFromZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/readDataPackageFromZenodo.md)
  downloads and reads data packages, or all members of a collection,
  from Zenodo
  ([\#60](https://github.com/BirdScanCommunity/birdscanR/issues/60)).
- [`mergeDataPackages()`](https://birdscancommunity.github.io/birdscanR/reference/mergeDataPackages.md)
  merges the data packages of several campaigns into one.
- [`citeDataPackages()`](https://birdscancommunity.github.io/birdscanR/reference/citeDataPackages.md)
  gives the references for the data packages used, as text and as
  BibTeX, following the citation rule of the BirdScan MR1 community.
- [`computeMTR()`](https://birdscancommunity.github.io/birdscanR/reference/computeMTR.md),
  [`computeDensity()`](https://birdscancommunity.github.io/birdscanR/reference/computeDensity.md)
  and
  [`createVPTS()`](https://birdscancommunity.github.io/birdscanR/reference/createVPTS.md)
  take a data package as input (new argument `dataPackage`). A merged
  package is computed per campaign (argument `campaignID` to select
  campaigns).

### Other new functionality

- [`createVPTS()`](https://birdscancommunity.github.io/birdscanR/reference/createVPTS.md)
  creates vertical profile time series as CSV files in line with the
  ALOFT data standard
  ([\#52](https://github.com/BirdScanCommunity/birdscanR/issues/52)).
- [`filterSpeedFeature37()`](https://birdscancommunity.github.io/birdscanR/reference/filterSpeedFeature37.md)
  filters unreasonable speed values of animals that flew through the
  radar beam for too short a time
  ([\#50](https://github.com/BirdScanCommunity/birdscanR/issues/50)).
- [`createTimeRangeForPlot()`](https://birdscancommunity.github.io/birdscanR/reference/createTimeRangeForPlot.md)
  creates a list of time ranges for plotting
  ([\#78](https://github.com/BirdScanCommunity/birdscanR/issues/78)).
- [`getCollectionTable()`](https://birdscancommunity.github.io/birdscanR/reference/getCollectionTable.md)
  and
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  have the optional argument `timeInterval` to limit the data retrieved
  from the database
  ([\#49](https://github.com/BirdScanCommunity/birdscanR/issues/49)).
- [`getEchoFeatures()`](https://birdscancommunity.github.io/birdscanR/reference/getEchoFeatures.md)
  can be limited to a range of echoes with the optional argument
  `echoIDRange`.
- `listOfRfFeaturesToExtract` of
  [`getEchoFeatures()`](https://birdscancommunity.github.io/birdscanR/reference/getEchoFeatures.md)
  and
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  can be set to ‘all’ to extract all features
  ([\#85](https://github.com/BirdScanCommunity/birdscanR/issues/85)).
- [`filterData()`](https://birdscancommunity.github.io/birdscanR/reference/filterData.md)
  can filter a whole
  [`extractDbData()`](https://birdscancommunity.github.io/birdscanR/reference/extractDbData.md)
  extract at once (new argument `dbExtract`), and also returns the
  filter settings used (`filtersApplied`).
- [`computeMTR()`](https://birdscancommunity.github.io/birdscanR/reference/computeMTR.md)
  and
  [`computeDensity()`](https://birdscancommunity.github.io/birdscanR/reference/computeDensity.md)
  have the new argument `blindTimes` for blind times that were already
  merged, e.g. saved with `saveBlindTimes = TRUE`.

### Bug fixes

- [`computeMTR()`](https://birdscancommunity.github.io/birdscanR/reference/computeMTR.md)
  and
  [`computeDensity()`](https://birdscancommunity.github.io/birdscanR/reference/computeDensity.md)
  dropped the last day of the requested time range. The whole time range
  is now computed, also for existing database extracts.
- [`mergeVisibilityAndManualBlindTimes()`](https://birdscancommunity.github.io/birdscanR/reference/mergeVisibilityAndManualBlindTimes.md)
  gave the whole first blind time of a protocol the type
  `protocolChange`, instead of only its block time (60 s), when that
  blind time was longer than 65 seconds and the protocol was not in
  `protocolData` (e.g. filtered out by pulse type). Manual blind times
  could then not replace the rest of it.
- [`mergeVisibilityAndManualBlindTimes()`](https://birdscancommunity.github.io/birdscanR/reference/mergeVisibilityAndManualBlindTimes.md)
  warned about overlapping manual blind times whenever more than one was
  given, also when they did not overlap.
- Connections to ‘PostgreSQL’ servers work again. The connection code is
  now in the separate function
  [`dbConnectBirdscanSQL()`](https://birdscancommunity.github.io/birdscanR/reference/dbConnectBirdscanSQL.md)
  ([commit
  337a6be](https://github.com/BirdScanCommunity/birdscanR/commit/337a6be473178eb9f35d545e1c7bb164ad951f76)).
- The documentation of
  [`loadManualBlindTimes()`](https://birdscancommunity.github.io/birdscanR/reference/loadManualBlindTimes.md)
  suggested writing the example blind times with
  [`write.csv()`](https://rdrr.io/r/utils/write.table.html), which adds
  a header row that is then read as a blind time.
- Some smaller bug fixes
  ([\#63](https://github.com/BirdScanCommunity/birdscanR/issues/63),
  [commit
  41288aa](https://github.com/BirdScanCommunity/birdscanR/commit/41288aa18898c95958372c5668f942b8ea9626a8)).

### Documentation and sample data

- New sample data: a database extract of 24-25 September 2024 in Sempach
  (Switzerland), used in the examples, which can now be run without a
  database. The example manual blind times (`data(manualBlindTimes)`)
  now fall within its period.
- New vignettes on data packages
  ([\#62](https://github.com/BirdScanCommunity/birdscanR/issues/62)),
  vertical profile time series, and extracting specific tables from the
  ‘Birdscan MR1’ ‘SQL’ database
  ([\#80](https://github.com/BirdScanCommunity/birdscanR/issues/80)).
  The ‘Getting Started’ vignette
  ([\#77](https://github.com/BirdScanCommunity/birdscanR/issues/77)) and
  the README
  ([\#66](https://github.com/BirdScanCommunity/birdscanR/issues/66))
  were updated.
- New [website](https://birdscancommunity.github.io/birdscanR/)
  ([\#67](https://github.com/BirdScanCommunity/birdscanR/issues/67)),
  contributing guide and code of conduct
  ([\#66](https://github.com/BirdScanCommunity/birdscanR/issues/66)),
  automatic checks on GitHub
  ([\#67](https://github.com/BirdScanCommunity/birdscanR/issues/67)),
  and consistent code style
  ([\#70](https://github.com/BirdScanCommunity/birdscanR/issues/70) and
  [\#74](https://github.com/BirdScanCommunity/birdscanR/issues/74)).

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
