# Species names in `tab_perutimber` separated by taxonomic component

`perutimber_sps_class` stores all species from `tab_perutimber` parsed
into uppercase components (genus, epithet, author, infraspecific ranks)
and their row identifier (`id`).

## Usage

``` r
perutimber_sps_class
```

## Format

A character matrix with 1,343 rows and 10 columns: `species`, `genus`,
`epithet`, `author`, `subspecies`, `variety`, `subvariety`, `forma`,
`subforma`, and `id`.

## Examples

``` r
data(perutimber_sps_class)
head(perutimber_sps_class)
#>      species                                         genus        
#> [1,] "LINDACKERIA PALUDOSA (BENTH.) GILG"            "LINDACKERIA"
#> [2,] "SAURAUIA SPECTABILIS HOOK."                    "SAURAUIA"   
#> [3,] "ALZATEA VERTICILLATA SUBSP. VERTICILLATA NULL" "ALZATEA"    
#> [4,] "ANACARDIUM GIGANTEUM W. HANCOCK EX ENGL."      "ANACARDIUM" 
#> [5,] "ANACARDIUM PARVIFOLIUM DUCKE"                  "ANACARDIUM" 
#> [6,] "ANTROCARYON AMAZONICUM (DUCKE) B.L. BURTT"     "ANTROCARYON"
#>      epithet        author                subspecies     variety subvariety
#> [1,] "PALUDOSA"     "(BENTH.) GILG"       ""             ""      ""        
#> [2,] "SPECTABILIS"  "HOOK."               ""             ""      ""        
#> [3,] "VERTICILLATA" "NULL"                "VERTICILLATA" ""      ""        
#> [4,] "GIGANTEUM"    "W. HANCOCK EX ENGL." ""             ""      ""        
#> [5,] "PARVIFOLIUM"  "DUCKE"               ""             ""      ""        
#> [6,] "AMAZONICUM"   "(DUCKE) B.L. BURTT"  ""             ""      ""        
#>      forma subforma id 
#> [1,] ""    ""       "1"
#> [2,] ""    ""       "2"
#> [3,] ""    ""       "3"
#> [4,] ""    ""       "4"
#> [5,] ""    ""       "5"
#> [6,] ""    ""       "6"
```
