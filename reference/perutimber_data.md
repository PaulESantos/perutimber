# Plant species metadata from the Catalogue of the timber forest species of the Amazon and the Peruvian Yunga

`perutimber_data` contains unique accepted taxon records and
ecological/use information from the Catalogue of the timber forest
species of the Amazon and the Peruvian Yunga, matching
`unique(tab_perutimber$accepted_name)` one-to-one.

## Usage

``` r
perutimber_data
```

## Format

A `data.frame` with 1,337 rows and 10 columns:

- accepted_name:

  A character vector. Unique accepted plant taxon name according to
  TNRS.

- accepted_name_author:

  A character vector. Authorship of `accepted_name`.

- accepted_family:

  A character vector. Family name of `accepted_name`.

- common_name:

  A character vector. Common names recorded for the species.

- accepted_name_rank:

  A character vector. Taxonomic rank (`"species"`, `"subspecies"`,
  `"variety"`).

- habit:

  A character vector. Growth habit.

- plant_height_m:

  A character vector. Plant height range in meters.

- regions:

  A character vector. Peruvian departments where the species is
  recorded.

- elevation_m:

  A character vector. Elevation range in meters.

- uses:

  A character vector. Reported timber or forestry uses.

## Examples

``` r
data(perutimber_data)
str(perutimber_data)
#> 'data.frame':    1337 obs. of  10 variables:
#>  $ accepted_name       : chr  "Abarema acreana" "Abarema adenophora" "Abarema auriculata" "Abarema jupunba" ...
#>  $ accepted_name_author: chr  "(J.F. Macbr.) L. Rico" "(Ducke) Barneby & J.W. Grimes" "(Benth.) Barneby & J.W. Grimes" "(Willd.) Britton & Killip" ...
#>  $ accepted_family     : chr  "Fabaceae" "Fabaceae" "Fabaceae" "Fabaceae" ...
#>  $ common_name         : chr  "Pashaco blanco" "No registra" "No registra" "Chunkámachari, Kuúp, Pashaquilla amarilla" ...
#>  $ accepted_name_rank  : chr  "species" "species" "species" "species" ...
#>  $ habit               : chr  "Árbol" "Árbol" "Árbol" "Árbol" ...
#>  $ plant_height_m      : chr  "30-35(-45) m." "(10-) 20-30 m." "25-35(-40) m." "20-30 m." ...
#>  $ regions             : chr  "LO." "AM, LO, PA." "LO." "AM, JU, LO, MD, PA, PU, SM." ...
#>  $ elevation_m         : chr  "100-500" "100-500" "100-500" "100-1000(-1500)" ...
#>  $ uses                : chr  "madera aserrada" "con aptitud maderable" "con aptitud maderable" "madera aserrada" ...
```
