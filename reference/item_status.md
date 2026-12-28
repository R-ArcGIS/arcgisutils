# Check the Status of an Item Job

`item_status()` reports the status of an asynchronous operation on an
item, such as a publish, an export, or an upload. `await_item()` checks
the status repeatedly until the operation finishes.

## Usage

``` r
item_status(
  item,
  job_id = NULL,
  job_type = NULL,
  ...,
  user = NULL,
  token = arc_token(),
  error_call = rlang::caller_env()
)

await_item(
  item,
  job_id = NULL,
  job_type = NULL,
  interval = 2,
  timeout = Inf,
  ...,
  user = NULL,
  token = arc_token(),
  error_call = rlang::caller_env()
)
```

## Arguments

- item:

  a `PortalItem` from
  [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
  or a scalar character item ID.

- job_id:

  optional. A scalar character job ID from a publish, export, or
  generate features request.

- job_type:

  optional. One of `"publish"`, `"export"`, `"generateFeatures"`, or
  `"createService"`. Required with `job_id`.

- ...:

  these dots are for future extensions and must be empty.

- user:

  the username that owns `item`. Taken from `item` when it is a
  `PortalItem`.

- token:

  an `httr2_token` as created by
  [`auth_code()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  or similar

- error_call:

  the caller environment to be used when propagating errors.

- interval:

  default `2`. The number of seconds to wait between checks.

- timeout:

  default `Inf`. The maximum number of seconds to wait.

## Value

A list with the elements `status`, `statusMessage`, and `itemId`.

## Details

**\[experimental\]**

The portal reports one of `"processing"`, `"partial"`, `"completed"`, or
`"failed"`. `"partial"` means that nobody has committed a multipart
upload yet. `await_item()` returns when the status is `"completed"` and
raises an error when the status is `"failed"` or when `timeout` elapses.

## References

[API
Reference](https://developers.arcgis.com/rest/users-groups-and-items/status/)

## Examples

``` r
if (FALSE) { # \dontrun{
set_arc_token(auth_user())

export <- export_item("b512083cd1b64e2da1d3f66dbb135956", "csv")
item_status(export$exportItemId, export$jobId, "export")
await_item(export$exportItemId, export$jobId, "export")
} # }
```
