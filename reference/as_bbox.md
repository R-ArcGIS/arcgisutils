# Coerce to a bounding box

Converts an extent to a
[`wk::rct()`](https://paleolimbot.github.io/wk/reference/rct.html),
optionally in a different CRS.

## Usage

``` r
as_bbox(x, crs = NULL, error_call = rlang::caller_env())
```

## Arguments

- x:

  An extent. See details.

- crs:

  Coordinate reference system to return. Anything
  [`wk::wk_crs()`](https://paleolimbot.github.io/wk/reference/wk_crs.html)
  accepts. Used as the CRS when `x` carries none.

- error_call:

  the caller environment to be used when propagating errors.

## Value

A `wk_rct`.

## Details

Accepts a `wk_rct`, an `sf` `bbox`, a length four numeric
`c(xmin, ymin, xmax, ymax)`, or must be parsed by
[`wk::wk_bbox()`](https://paleolimbot.github.io/wk/reference/wk_bbox.html)\`.

## Examples

``` r
as_bbox(c(-104, 35.6, -94.32, 41), crs = 4326)
#> <wk_rct[1] with CRS=EPSG:4326>
#> [1] [-104 35.6 -94.32 41]
```
