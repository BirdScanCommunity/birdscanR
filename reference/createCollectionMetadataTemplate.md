# Create MR1 Collection Metadata Template

`createCollectionMetadataTemplate()` writes a commented YAML template
with the metadata of a collection of MR1 records on Zenodo: collection
ID, level (`owner` or `community`), title, description, version, owner,
licence, keywords, contributors, members (DOIs of the records in the
collection), related identifiers and suggested citation. Fill in the
template and pass its path to the `metadata` argument of
[`uploadCollectionToZenodo()`](https://birdscancommunity.github.io/birdscanR/reference/uploadCollectionToZenodo.md).

## Usage

``` r
createCollectionMetadataTemplate(filePath, overwrite = FALSE)
```

## Arguments

- filePath:

  Path of the YAML file to write.

- overwrite:

  logical. If `TRUE`, an existing file is overwritten. Default is
  `FALSE`.

## Value

The path of the written file, invisibly.

## See also

Other write file functions:
[`addZenodoRelatedIdentifiers()`](https://birdscancommunity.github.io/birdscanR/reference/addZenodoRelatedIdentifiers.md),
[`checkDataPackageMetadata()`](https://birdscancommunity.github.io/birdscanR/reference/checkDataPackageMetadata.md),
[`compileData()`](https://birdscancommunity.github.io/birdscanR/reference/compileData.md),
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
# Write the collection metadata template
# ===========================================================================
metadataFile = file.path(tempdir(), "SOI_BirdScanMR1_collection.yaml")
createCollectionMetadataTemplate(filePath = metadataFile, overwrite = TRUE)
```
