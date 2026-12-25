# Row positions of the first 3 letters of genus names in `tab_perutimber`

`tab_perutimber_position` reports the starting row position of each
genus and its first three letters (`triphthong`) in `tab_perutimber`. It
is retained for backward compatibility; internal matching now uses a
hash-based genus index built from `perutimber_sps_class`.

## Usage

``` r
tab_perutimber_position
```

## Format

A `data.frame` with 399 rows and 3 columns:

- position:

  An integer vector. Starting row position of the genus in
  `tab_perutimber`.

- triphthong:

  A character vector. First three letters of the genus name.

- genus:

  A character vector. Corresponding uppercase genus name.

## Examples

``` r
data(tab_perutimber_position)
str(tab_perutimber_position)
#> 'data.frame':    399 obs. of  3 variables:
#>  $ position  : int  1 2 3 4 6 7 8 9 13 19 ...
#>  $ triphthong: chr  "LIN" "SAU" "ALZ" "ANA" ...
#>  $ genus     : chr  "LINDACKERIA" "SAURAUIA" "ALZATEA" "ANACARDIUM" ...
```
