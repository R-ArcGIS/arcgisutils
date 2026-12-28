# List a Portal Item's Resources

`arc_item_resources()` lists the files stored in an item's resources
folder, such as the Parquet files behind a `"Parquet Feature Layer"`.

## Usage

``` r
arc_item_resources(
  item,
  page_size = 50,
  max_pages = Inf,
  .progress = TRUE,
  host = arc_host(),
  token = arc_token(),
  error_call = rlang::caller_env()
)
```

## Arguments

- item:

  a `PortalItem` from
  [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
  or a scalar character item ID.

- page_size:

  a scalar integer between 1 and 100 indicating the number of responses
  per page.

- max_pages:

  the maximum number of pages to fetch. By default fetches all pages.

- .progress:

  default `TRUE`. Whether to display a progress bar for requests.

- host:

  default `"https://www.arcgis.com"`. The host of your ArcGIS Portal.

- token:

  an `httr2_token` as created by
  [`auth_code()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  or similar

- error_call:

  the caller environment to be used when propagating errors.

## Value

A `data.frame` with one row per resource. `arc_item_resources()`
converts the `created` and `expires` columns to date-times. Zero rows if
there are none.

## Details

**\[experimental\]**

## References

[API
Reference](https://developers.arcgis.com/rest/users-groups-and-items/item-resources/)

## See also

Other portal item:
[`add_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md),
[`arc_add_item_resource()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_add_item_resource.md),
[`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md),
[`arc_item_data()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_data.md),
[`arc_related_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_related_items.md),
[`copy_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/copy_item.md),
[`delete_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/delete_item.md),
[`delete_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/delete_items.md),
[`move_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/move_items.md),
[`portal_enums`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md),
[`protect_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/protect_item.md),
[`reassign_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/reassign_item.md),
[`set_content_status()`](https://github.com/R-ArcGIS/arcgisutils/reference/set_content_status.md),
[`set_item_categories()`](https://github.com/R-ArcGIS/arcgisutils/reference/set_item_categories.md),
[`share_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/share_item.md),
[`update_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_item.md),
[`update_thumbnail()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_thumbnail.md),
[`upload_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_file.md),
[`upload_large_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_large_file.md)

## Examples

``` r
if (FALSE) { # \dontrun{
set_arc_token(auth_user())

arc_item_resources("fd6e506c77de46d5ad401528f74b5d5e")
} # }
```
