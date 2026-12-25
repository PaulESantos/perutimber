# Taxonomic Name Matching Workflow

This vignette demonstrates how to validate plant names and retrieve
catalog metadata with **perutimber**, including common edge cases
encountered in forest inventory datasets.

``` r

library(perutimber)
```

## 1. Quick presence check with `search_perutimber()`

[`search_perutimber()`](https://paulesantos.github.io/perutimber/reference/search_perutimber.md)
takes a character vector of taxon names and returns a character vector
of the same length:

- `"Present"`: exact standardized match in the catalogue.
- `"P_updated_name"`: fuzzy match found within `max_distance`.
- `""`: no match found.

``` r

splist <- c(
  "Swietenia macrophylla",
  "swietenia  macrophylla",
  "Carapa guianensis",
  "Welfia alfredi",
  "Poa annua"
)

data.frame(
  submitted = splist,
  status = search_perutimber(splist),
  stringsAsFactors = FALSE
)
#>                submitted         status
#> 1  Swietenia macrophylla        Present
#> 2 swietenia  macrophylla        Present
#> 3      Carapa guianensis        Present
#> 4         Welfia alfredi P_updated_name
#> 5              Poa annua
```

Standardization is automatic and case-insensitive: extra whitespace,
underscores (`_`), `cf.`, `aff.`, and hybrid markers (`x`) are
normalized before matching.

## 2. Retrieving catalog metadata with `get_perutimber_data()`

Use
[`get_perutimber_data()`](https://paulesantos.github.io/perutimber/reference/get_perutimber_data.md)
to fetch ecological and forestry information for every matched species:

``` r

meta <- get_perutimber_data(c(
  "Euterpe precatoria var. precatorio",
  "Welfia alfredi",
  "Guarea kunthiana",
  "Poa annua"
))
meta[, c("names_submitted", "accepted_name", "accepted_family", "habit", "regions")]
#>                      names_submitted                      accepted_name
#> 1 Euterpe precatoria var. precatorio Euterpe precatoria var. precatoria
#> 2                     Welfia alfredi                    Welfia alfredii
#> 3                   Guarea kunthiana                   Guarea kunthiana
#>   accepted_family         habit                                 regions
#> 1       Arecaceae Palma arbórea                     AM, LO, MD, PA, SM.
#> 2       Arecaceae Palma arbórea                                     PA.
#> 3       Meliaceae         Árbol AM, CA, CU, HU, LO, MD, PA, PU, SM, UC.
```

## 3. Controlling matching sensitivity with `max_distance`

`max_distance` accepts either:

- A **fraction** in `(0, 1)` of the binomial length (default `0.2`),
  e.g. for a 15-character name, `0.2` allows up to
  `ceiling(15 * 0.2) = 3` edits.
- An **integer** (`>= 1`) specifying the exact maximum Levenshtein edit
  distance.

``` r

query <- c("Welfia alfredi", "Cedrela odoratoo")

data.frame(
  query = query,
  exact_only = search_perutimber(query, max_distance = 0),
  dist_1 = search_perutimber(query, max_distance = 1),
  dist_2 = search_perutimber(query, max_distance = 2),
  stringsAsFactors = FALSE
)
#> Warning in search_pt(splist = splist, max_distance = max_distance, show_correct
#> = TRUE): No match found for the species list provided. Try increasing the
#> 'max_distance' argument.
#>              query exact_only         dist_1         dist_2
#> 1   Welfia alfredi            P_updated_name P_updated_name
#> 2 Cedrela odoratoo                           P_updated_name
```

## 4. Auditing staged matches with `search_pt()`

The internal helper `perutimber:::search_pt()` exposes the full staged
matching output along with auditable attributes (`match_type`,
`match_distance`, and `match.names`):

``` r

res <- perutimber:::search_pt(
  c(
    "Swietenia macrophylla",
    "Virola parkeri",
    "Welfia alfredi",
    "Swieteni macrophylla"
  ),
  max_distance = 1,
  show_correct = TRUE,
  genus_fuzzy = TRUE
)

data.frame(
  submitted = res$name_submitted,
  accepted = res$accepted_name,
  status = res$taxonomic_status,
  correct = res$Correct,
  match_type = attr(res, "match_type"),
  edit_dist = attr(res, "match_distance"),
  stringsAsFactors = FALSE
)
#>               submitted              accepted   status correct
#> 1 Swietenia macrophylla Swietenia macrophylla Accepted    TRUE
#> 2        Virola parkeri         Viola diffusa  Synonym    TRUE
#> 3        Welfia alfredi       Welfia alfredii Accepted   FALSE
#> 4  Swieteni macrophylla Swietenia macrophylla Accepted   FALSE
#>                  match_type edit_dist
#> 1                     exact         0
#> 2                     exact         0
#> 3                     fuzzy         1
#> 4 fuzzy_genus_exact_epithet         1
```

For inventories with many repeated species names, queries are
deduplicated internally before matching and mapped back to the original
input order, keeping lookups fast even on large species lists.

## 5. Handling common edge cases

### Latin orthographic variants (`grammar_check = TRUE`)

``` r

res_gram <- perutimber:::search_pt(
  "Welfia alfredi",
  max_distance = 0,
  grammar_check = TRUE
)
res_gram[, c("name_submitted", "accepted_name", "taxonomic_status")]
#>   name_submitted   accepted_name taxonomic_status
#> 1 Welfia alfredi Welfia alfredii         Accepted
attr(res_gram, "match_type")
#> [1] "grammar"
```

### Empty vectors and unmatched names

``` r

search_perutimber(character(0))
#> character(0)
nrow(get_perutimber_data(character(0)))
#> [1] 0
search_perutimber(c("Foo bar", "Baz qux"))
#> Warning in search_pt(splist = splist, max_distance = max_distance, show_correct
#> = TRUE): No match found for the species list provided. Try increasing the
#> 'max_distance' argument.
#> [1] "" ""
```
