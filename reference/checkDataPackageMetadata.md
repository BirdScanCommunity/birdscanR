# Check MR1 Data Package or Collection Metadata

`checkDataPackageMetadata()` checks a metadata file (or list) before it
is used, and lists all problems at once: the metadata of a data package
(see
[`createDataPackageMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackageMetadataTemplate.md)
and
[`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md))
or, if it has a `collectionID`, of a collection (see
[`createCollectionMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createCollectionMetadataTemplate.md)
and
[`uploadCollectionToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadCollectionToZenodo.md)).
These are the same checks that
[`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md)
and
[`uploadCollectionToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadCollectionToZenodo.md)
run before they start.

## Usage

``` r
checkDataPackageMetadata(metadata)
```

## Arguments

- metadata:

  path to a YAML file, or a named list with the same structure.

## Value

A character vector with the problems found (empty if none), invisibly.
The problems are also shown as message.

## See also

Other write file functions:
[`addZenodoRelatedIdentifiers()`](https://birdscancommunity.github.io/birdscanR/reference/addZenodoRelatedIdentifiers.md),
[`compileData()`](https://birdscancommunity.github.io/birdscanR/reference/compileData.md),
[`createCollectionMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createCollectionMetadataTemplate.md),
[`createDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackage.md),
[`createDataPackageMetadataTemplate()`](https://birdscancommunity.github.io/birdscanR/reference/createDataPackageMetadataTemplate.md),
[`editDataPackageMetadata()`](https://birdscancommunity.github.io/birdscanR/reference/editDataPackageMetadata.md),
[`linkCollectionMembers()`](https://birdscancommunity.github.io/birdscanR/reference/linkCollectionMembers.md),
[`saveMTR()`](https://birdscancommunity.github.io/birdscanR/reference/saveMTR.md),
[`savePlotToFile()`](https://birdscancommunity.github.io/birdscanR/reference/savePlotToFile.md),
[`uploadCollectionToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadCollectionToZenodo.md),
[`uploadDataPackageToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadDataPackageToZenodo.md),
[`validateDataPackage()`](https://birdscancommunity.github.io/birdscanR/reference/validateDataPackage.md)

## Author

Birgen Haest

## Examples

``` r
# Check the example metadata template
# ===========================================================================
checkDataPackageMetadata(system.file("extdata", "dataPackage", "metadataTemplate.yaml",
  package = "birdscanR"
))
#> The data package metadata are valid.
```
