# Database Review and Taxonomic Integrity

This vignette provides a reproducible review of the internal datasets
shipped with **perutimber**, based on the *Catalogue of the timber
forest species of the Amazon and the Peruvian Yunga* (Vásquez Martínez &
Rojas Gonzáles, 2022).

``` r

library(perutimber)
data(tab_perutimber)
data(perutimber_sps_class)
data(tab_perutimber_position)
data(perutimber_data)
```

## 1. Dataset overview

The package includes four coordinated datasets:

``` r

data.frame(
  dataset = c(
    "tab_perutimber",
    "perutimber_sps_class",
    "tab_perutimber_position",
    "perutimber_data"
  ),
  class = c(
    class(tab_perutimber)[1],
    class(perutimber_sps_class)[1],
    class(tab_perutimber_position)[1],
    class(perutimber_data)[1]
  ),
  rows = c(
    nrow(tab_perutimber),
    nrow(perutimber_sps_class),
    nrow(tab_perutimber_position),
    nrow(perutimber_data)
  ),
  cols = c(
    ncol(tab_perutimber),
    ncol(perutimber_sps_class),
    ncol(tab_perutimber_position),
    ncol(perutimber_data)
  )
)
#>                   dataset      class rows cols
#> 1          tab_perutimber data.frame 1343   12
#> 2    perutimber_sps_class     matrix 1343   10
#> 3 tab_perutimber_position data.frame  399    3
#> 4         perutimber_data data.frame 1337   10
```

- **`tab_perutimber`**: Taxonomic backbone mapping submitted catalogue
  names to TNRS-resolved accepted names.
- **`perutimber_sps_class`**: Uppercase parsed components (`genus`,
  `epithet`, `author`, infraspecific ranks) and row identifier (`id`)
  used by the internal matching engine.
- **`tab_perutimber_position`**: Legacy genus starting-position table
  retained for backward compatibility.
- **`perutimber_data`**: Unique accepted-name catalog metadata (common
  names, habit, height, regions, elevation, and uses).

## 2. Taxonomic composition

### Status and rank distribution

``` r

table(tab_perutimber$taxonomic_status, useNA = "ifany")
#> 
#>   Accepted No opinion    Synonym 
#>       1335          2          6
table(tab_perutimber$rank, useNA = "ifany")
#> 
#>    species subspecies    variety 
#>       1249         53         41
```

### Top families and genera

``` r

fam_counts <- sort(table(tab_perutimber$accepted_family), decreasing = TRUE)
head(fam_counts, 10)
#> 
#>         Fabaceae        Lauraceae       Sapotaceae       Annonaceae 
#>              162              135               69               68 
#>        Malvaceae         Moraceae Chrysobalanaceae      Burseraceae 
#>               64               59               57               44 
#>        Rubiaceae    Euphorbiaceae 
#>               42               36

gen_counts <- sort(table(tab_perutimber$input_genus), decreasing = TRUE)
head(gen_counts, 10)
#> 
#>    Ocotea  Pouteria   Protium Nectandra   Sloanea Guatteria     Ficus    Virola 
#>        39        38        30        27        24        23        22        20 
#>  Vochysia      Inga 
#>        19        18
```

In total, the catalogue covers **102 families**, **399 genera**, **1343
input records**, and **1337 unique accepted names**.

## 3. Referential integrity checks

The following checks verify that `perutimber_data` maps one-to-one to
`unique(tab_perutimber$accepted_name)` with no missing, blank, or
duplicated accepted names:

``` r

dup_in_data <- sum(duplicated(perutimber_data$accepted_name))
blank_in_data <- sum(
  is.na(perutimber_data$accepted_name) | perutimber_data$accepted_name == ""
)
missing_in_data <- length(setdiff(
  unique(tab_perutimber$accepted_name),
  perutimber_data$accepted_name
))
extra_in_data <- length(setdiff(
  unique(perutimber_data$accepted_name),
  unique(tab_perutimber$accepted_name)
))
id_aligned <- identical(
  as.integer(perutimber_sps_class[, "id"]),
  seq_len(nrow(tab_perutimber))
)

data.frame(
  check = c(
    "Duplicated accepted_name in perutimber_data",
    "Blank or NA accepted_name in perutimber_data",
    "Accepted names missing from perutimber_data",
    "Extra accepted names in perutimber_data",
    "perutimber_sps_class IDs aligned with tab_perutimber"
  ),
  value = c(dup_in_data, blank_in_data, missing_in_data, extra_in_data, id_aligned)
)
#>                                                  check value
#> 1          Duplicated accepted_name in perutimber_data     0
#> 2         Blank or NA accepted_name in perutimber_data     0
#> 3          Accepted names missing from perutimber_data     0
#> 4              Extra accepted names in perutimber_data     0
#> 5 perutimber_sps_class IDs aligned with tab_perutimber     1
```

## 4. Notable structural cases

### Non-contiguous genera in `tab_perutimber`

Because `tab_perutimber` is ordered by `accepted_family` and
`input_genus`, synonyms placed in a different family can split a genus
into separate row blocks. For example, `Virola` appears both in
`Myristicaceae` and in `Violaceae` (as synonyms of `Viola`):

``` r

rle_genus <- rle(toupper(tab_perutimber$input_genus))
split_genera <- unique(rle_genus$values[duplicated(rle_genus$values)])
split_genera
#> [1] "VIROLA"

subset(
  tab_perutimber,
  toupper(input_genus) %in% split_genera,
  select = c(id_cat, input_genus, input_epitheton, taxonomic_status, accepted_name, accepted_family)
)[c(1:3, 18:20), ]
#>        id_cat input_genus input_epitheton taxonomic_status       accepted_name
#> 984   984VIAL      Virola     albidiflora         Accepted  Virola albidiflora
#> 985   985VICA      Virola     caducifolia         Accepted  Virola caducifolia
#> 986   986VICA      Virola      calophylla         Accepted   Virola calophylla
#> 1001 1001VISU      Virola    surinamensis         Accepted Virola surinamensis
#> 1310 1310VIPA      Virola         parkeri          Synonym       Viola diffusa
#> 1311 1311VIEX      Virola          excisa          Synonym  Viola hamiltoniana
#>      accepted_family
#> 984    Myristicaceae
#> 985    Myristicaceae
#> 986    Myristicaceae
#> 1001   Myristicaceae
#> 1310       Violaceae
#> 1311       Violaceae
```

To guarantee that every species in a split genus is found regardless of
row order, the internal matching engine builds a hash-backed genus index
from `perutimber_sps_class` instead of relying on contiguous row ranges
from `tab_perutimber_position`.

### Repeated binomials (infraspecific taxa and synonyms)

Several `genus + epithet` pairs appear more than once in
`tab_perutimber` because multiple infraspecific ranks (subspecies or
varieties) share the same binomial:

``` r

bino <- paste(toupper(tab_perutimber$input_genus), toupper(tab_perutimber$input_epitheton))
sum(duplicated(bino))
#> [1] 30
head(sort(table(bino)[table(bino) > 1], decreasing = TRUE), 10)
#> bino
#> CHRYSOPHYLLUM SANGUINOLENTUM          MACROLOBIUM GRACILE 
#>                            3                            3 
#>           PEREBEA GUIANENSIS           POUTERIA CUSPIDATA 
#>                            3                            3 
#>               POUTERIA TORTA         DIPLOTROPIS PURPUREA 
#>                            3                            2 
#>           DRYPETES AMAZONICA             HEVEA GUIANENSIS 
#>                            2                            2 
#>             HEVEA PAUCIFLORA          HUMIRIA BALSAMIFERA 
#>                            2                            2
```

When a user submits only a binomial that matches multiple records, the
matching pipeline resolves ties deterministically by preferring the
record with more matching subcategories, then `Accepted` status, and
finally the first row index (emitting a warning so users can inspect
ties).

## 5. Summary of catalog curation

Recent data curation resolved:

- **Four missing `accepted_name` entries** in `perutimber_data` that
  were present in `tab_perutimber` (`Ocotea oblonga subsp. oblonga`,
  `Tachigali inca`, `Tachigali rodolfo-rocioii`, and `Virola cumala`).
- **Two duplicated `accepted_name` entries** in `perutimber_data`
  (`Guarea kunthiana` and `Ocotea aciphylla`), consolidated into single
  accepted records while preserving unique common names and department
  records.
