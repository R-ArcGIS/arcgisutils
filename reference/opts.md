# Configuration Options

These options are used to customize behavior of the R packages within
the R-ArcGIS Bridge project.

### Custom Headers: `arcgis.req_headers`

A named list that is injected into all requests in
[`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md)
via
[httr2::req_headers](https://httr2.r-lib.org/reference/req_headers.html).

Use this to inject, for example, a `Referer` header.

### Debug Requests: `arcgis.req_debug`

When configured by a package, will print the cURL request created by the
used package via
[httr2::httr2_translate](https://httr2.r-lib.org/reference/httr2_translate.html).

## Examples

``` r
options(
  "arcgis.req_headers" = list(
    referer = "https://myportal.com",
    `X-Custom-Header` = "sneaky-value"
  )
)
# see the headers
arc_base_req("https://arcgis.com")
#> <httr2_request>
#> GET https://arcgis.com
#> Headers:
#> * referer        : "https://myportal.com"
#> * X-Custom-Header: "sneaky-value"
#> Body: empty
#> Options:
#> * useragent: "arcgisutils v0.7.0"
#> Policies:
#> * retry_max_tries        : 3
#> * retry_on_failure       : TRUE
#> * retry_is_transient     : <function>
#> * retry_failure_threshold: Inf
#> * retry_failure_timeout  : 30
#> * retry_realm            : "arcgis.com"
```
