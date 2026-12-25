# List of plant species names according to the Catalogue of the timber forest species of the Amazon and the Peruvian Yunga

`tab_perutimber` contains taxonomic records belonging to all timber
forest species of the Amazon and the Peruvian Yunga (1,343 rows
representing 1,337 unique accepted names).

## Usage

``` r
tab_perutimber
```

## Format

A `data.frame` with 1,343 rows and 12 columns:

- id_cat:

  A character vector. Fixed species identifier of the input taxon in the
  Catalogue of the timber forest species of the Amazon and the Peruvian
  Yunga (CTSAPY).

- input_genus:

  A character vector. Input genus of the corresponding species name
  listed in CTSAPY.

- input_epitheton:

  A character vector. Specific epithet of the corresponding species name
  listed in CTSAPY.

- rank:

  A character vector. Taxonomic rank (`"species"`, `"subspecies"`,
  `"variety"`).

- input_subspecies_epitheton:

  A character vector. Infraspecific epithet when rank is below species.

- taxonomic_status:

  A character vector. Taxonomic status (`"Accepted"`, `"Synonym"`,
  `"No opinion"`) according to TNRS.

- accepted_name:

  A character vector. Accepted plant taxon name according to TNRS.

- accepted_family:

  A character vector. Family name of `accepted_name`.

- accepted_name_author:

  A character vector. Authorship of `accepted_name`.

- tnrs_name_id:

  A character vector. Identifier from TNRS output.

- accepted_name_url:

  A character vector. URL with taxon information.

- source:

  A character vector. Source database reported by TNRS.

## References

Vásquez Martínez, R., & Rojas Gonzáles, R. D. P. (2022). Catálogo de las
especies forestales maderables de la Amazonía y la Yunga Peruana.
Revista Forestal del Perú, 37(3, Número Especial), 5-138. Boyle, B. L.,
Matasci, N., Mozzherin, D., Rees, T., Barbosa, G. C., Kumar Sajja, R., &
Enquist, B. J. (2021). Taxonomic Name Resolution Service, version 5.0.
Botanical Information and Ecology Network. https://tnrs.biendata.org/
(accessed Mar 21, 2023).

## Examples

``` r
data(tab_perutimber)
str(tab_perutimber)
#> 'data.frame':    1343 obs. of  12 variables:
#>  $ id_cat                    : chr  "1LIPA" "2SASP" "3ALVE" "4ANGI" ...
#>  $ input_genus               : chr  "Lindackeria" "Saurauia" "Alzatea" "Anacardium" ...
#>  $ input_epitheton           : chr  "paludosa" "spectabilis" "verticillata" "giganteum" ...
#>  $ rank                      : chr  "species" "species" "subspecies" "species" ...
#>  $ input_subspecies_epitheton: chr  "null" "null" "verticillata" "null" ...
#>  $ taxonomic_status          : chr  "Accepted" "Accepted" "Accepted" "Accepted" ...
#>  $ accepted_name             : chr  "Lindackeria paludosa" "Saurauia spectabilis" "Alzatea verticillata subsp. verticillata" "Anacardium giganteum" ...
#>  $ accepted_family           : chr  "Achariaceae" "Actinidiaceae" "Alzateaceae" "Anacardiaceae" ...
#>  $ accepted_name_author      : chr  "(Benth.) Gilg" "Hook." "null" "W. Hancock ex Engl." ...
#>  $ tnrs_name_id              : chr  "255690" "4951" "9073" "13175" ...
#>  $ accepted_name_url         : chr  "http://www.tropicos.org/Name/13200675" "http://www.tropicos.org/Name/500185" "http://www.tropicos.org/Name/1000003" "http://www.tropicos.org/Name/1300075" ...
#>  $ source                    : chr  "tropicos" "tropicos" "tropicos" "tropicos" ...
```
