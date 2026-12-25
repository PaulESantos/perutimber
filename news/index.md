# Changelog

## perutimber 0.2.0

### Major improvements

- Refactored the taxonomic name matching engine following the staged
  matching design of `wcvpmatch` (zero new runtime dependencies):
  - Added an in-memory, content-validated hash index (`.get_pt_index()`)
    that replaces range-based lookups on `tab_perutimber_position`,
    fixing lookups for non-contiguous genera such as `Virola` (split
    between *Myristicaceae* and *Violaceae*).
  - Deduplicated standardized queries before matching and expanded
    results back to original input order.
  - Separated output types (`matched_id`, `match_flags`, `homonyms`,
    `match_type`, `match_distance`) to eliminate character-matrix
    coercion bugs.
  - Eliminated redundant
    [`utils::adist()`](https://rdrr.io/r/utils/adist.html) calls with a
    single-pass helper (`.adist_candidates()`).
  - Added species-supported tie-breaking for fuzzy genus matches when
    `genus_fuzzy = TRUE`.

### Bug fixes

- Fixed character-subscript and tie-reindexing bugs in `.fuzzy_match()`.
- Fixed global fallback behavior when `genus_fuzzy = FALSE`.
- Fixed
  [`search_perutimber()`](https://paulesantos.github.io/perutimber/reference/search_perutimber.md)
  to rely on standardized matching results (`match_type == "exact"`)
  instead of raw case-sensitive string equality.
- Vectorized
  [`get_perutimber_data()`](https://paulesantos.github.io/perutimber/reference/get_perutimber_data.md)
  with [`match()`](https://rdrr.io/r/base/match.html) and handled empty
  inputs, unmatched queries, and missing/duplicate catalog entries
  safely.
- Fixed silent vector recycling and trailing infraspecific ranks in
  `.classify_algo()`, plus empty-input handling in `.splist_classify()`,
  [`search_pt()`](https://paulesantos.github.io/perutimber/reference/search_pt.md),
  and `pt_fuzzy_search()`.
- Fixed edge cases in `.find_mat()`, `.sub_lat()`, and `.sub_common()`.

### Data updates

- Curated `perutimber_data` to achieve exact one-to-one correspondence
  with `unique(tab_perutimber$accepted_name)` (1,337 unique accepted
  names, 0 duplicates, 0 missing, 0 blank/extra rows):
  - Recovered four truncated/blank accepted names
    (`Ocotea oblonga subsp. oblonga`, `Tachigali inca`,
    `Tachigali rodolfo-rocioii`, `Virola cumala`).
  - Consolidated two duplicated accepted names (`Guarea kunthiana` and
    `Ocotea aciphylla`) without losing common names or department
    records.

### Documentation and tests

- Added two vignettes: `database-review` and `name-matching-workflow`.
- Updated roxygen documentation, `man/*.Rd` files, and `README.Rmd` to
  reflect the staged matching pipeline, auditable attributes, and
  updated dataset dimensions.
- Expanded `testthat` test suite to cover standardization, split genera,
  deduplication, `genus_fuzzy`, `grammar_check`, edge cases, and dataset
  referential integrity.

## perutimber 0.1.0

CRAN release: 2023-09-20

- Initial CRAN release.
