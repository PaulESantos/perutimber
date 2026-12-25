# Search species names in the Catalogue of the timber forest species of the Amazon and the Peruvian Yunga

Checks whether each name in a character vector is present in the
"Catalogue of the timber forest species of the Amazon and the Peruvian
Yunga". Matching is performed via a staged pipeline (exact standardized
match first, followed by optional fuzzy matching).

## Usage

``` r
search_perutimber(splist, max_distance = 0.2)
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

A character vector of the same length as `splist` with three possible
values:

- `"Present"`: exact standardized match found in the catalogue
  (case-insensitive; ignores extra whitespace, `cf.`, `aff.`, and `_`).

- `"P_updated_name"`: fuzzy or approximate match found within
  `max_distance`.

- `""`: no match found in the catalogue.

## Examples

``` r
# Search for multiple species in a vector
splist <- c("Euterpe precatoria var. precatorio",
            "Welfia alfredi",
            "Hibiscus abelmoschus var. betulifolius")
search_perutimber(splist)
#> [1] "Present"        "P_updated_name" ""              

# Search for multiple species in a data.frame
df_splist <- data.frame(splist = splist)
df_splist$perutimber <- search_perutimber(df_splist$splist)
```
