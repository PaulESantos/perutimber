# Get perutimber data

Matches a vector of plant names against the "Catalogue of the timber
forest species of the Amazon and the Peruvian Yunga" and returns the
corresponding catalog information for every matched taxon. If a
submitted name is valid, `accepted_name` matches it directly; otherwise,
`accepted_name` returns the closest accepted name within `max_distance`.

## Usage

``` r
get_perutimber_data(splist, max_distance = 0.2)
```

## Arguments

- splist:

  A character vector specifying the input taxa. Each element should
  include a genus and specific epithet and, optionally, an infraspecific
  rank, infraspecific epithet, and author name. Only valid characters
  are allowed (see
  [`base::validEnc`](https://rdrr.io/r/base/validUTF8.html)).

- max_distance:

  Maximum generalized Levenshtein distance allowed when comparing a
  submitted name with the closest reference name in the catalogue. It
  can be expressed as an integer (number of insertions, deletions, or
  substitutions) or as a fraction of the binomial name length. For
  example, for a name of length 10, `max_distance = 0.1` allows one
  change, while `max_distance = 2` allows two changes.

## Value

A `data.frame` containing the matched species and catalog metadata with
columns: `names_submitted`, `accepted_name`, `accepted_name_author`,
`accepted_family`, `common_name`, `accepted_name_rank`, `habit`,
`plant_height_m`, `regions`, `elevation_m`, and `uses`. Returns an empty
`data.frame` with the same columns if no matches are found or `splist`
is empty.

## Examples

``` r
splist <- c("Euterpe precatoria var. precatorio",
            "Welfia alfredi",
            "Hibiscus abelmoschus var. betulifolius")
get_perutimber_data(splist)
#>                      names_submitted                      accepted_name
#> 1 Euterpe precatoria var. precatorio Euterpe precatoria var. precatoria
#> 2                     Welfia alfredi                    Welfia alfredii
#>    accepted_name_author accepted_family         common_name accepted_name_rank
#> 1                             Arecaceae Huasaí, Saké, Tsáke            variety
#> 2 A.J. Hend. & Villalba       Arecaceae              Camona            species
#>           habit plant_height_m             regions     elevation_m
#> 1 Palma arbórea   8-18(-25) m. AM, LO, MD, PA, SM. 100-1000(-2000)
#> 2 Palma arbórea  10-20(-25) m.                 PA.       1400-1700
#>                    uses
#> 1       madera aserrada
#> 2 con aptitud maderable
```
