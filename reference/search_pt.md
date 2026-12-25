# Search plant names according to the Catalogue of the timber forest species of the Amazon and the Peruvian Yunga

Reconciles plant taxon names against the "Catalogue of the timber forest
species of the Amazon and the Peruvian Yunga" using a staged exact,
grammatical, and fuzzy matching pipeline.

## Usage

``` r
search_pt(
  splist,
  max_distance = 0.2,
  show_correct = FALSE,
  genus_fuzzy = FALSE,
  grammar_check = FALSE,
  progress_bar = FALSE
)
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

- show_correct:

  Logical. If `TRUE`, adds a logical `Correct` column indicating whether
  the submitted name had an exact match (`match_type == "exact"`).

- genus_fuzzy:

  Logical. If `TRUE`, allows fuzzy matching of genus names and global
  fuzzy fallback when no match is found within exact genus candidates.
  Defaults to `FALSE`.

- grammar_check:

  Logical. If `TRUE`, tests common Latin orthographic variants (e.g.
  `-i`/`-ii`/`-ei`, `-ae`/`-iae`, `-ifolia`/`-iifolia`) before falling
  back to fuzzy matching. Defaults to `FALSE`.

- progress_bar:

  Logical. If `TRUE`, displays a text progress bar for queries that are
  not resolved in the vectorized exact-match stage. Defaults to `FALSE`.

## Value

A `data.frame` containing `name_submitted` and matched columns from
[`perutimber::tab_perutimber`](https://paulesantos.github.io/perutimber/reference/tab_perutimber.md),
or `NULL` when no matches are found or `splist` is empty.

## Details

Duplicate standardized inputs are deduplicated internally and mapped
back to the original input order. The algorithm applies three stages:

1.  Vectorized exact matching on normalized binomial/infraspecific keys.

2.  Genus resolution (exact or fuzzy when `genus_fuzzy = TRUE`),
    resolving ties by preferring genera that contain the exact specific
    epithet.

3.  Within-genus matching (direct epithet, optional grammar variants,
    and single-pass Levenshtein fuzzy matching).

The returned `data.frame` includes auditable attributes:

- `match.names`: logical `data.frame` of matched taxonomic components.

- `match_type`: character vector (`"exact"`,
  `"fuzzy_genus_exact_epithet"`, `"grammar"`, `"fuzzy"`, or `NA`).

- `match_distance`: numeric vector of edit distances.

- `matched_mult`: submitted names with multiple tied matches (when
  present).

## References

Vásquez Martínez and Rojas Gonzáles (2022) titled "Catálogo de las
especies forestales maderables de la Amazonía y la Yunga Peruana" in
Revista Forestal del Perú 37(3, Número Especial): 5-138.
https://revistas.lamolina.edu.pe/index.php/rfp/article/view/1956.
