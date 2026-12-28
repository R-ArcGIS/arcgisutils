# Add a Resource to a Portal Item

`arc_add_item_resource()` uploads a local file, or a string of text, to
an item's resources folder.

## Usage

``` r
arc_add_item_resource(
  item,
  file = NULL,
  text = NULL,
  file_name = NULL,
  prefix = NULL,
  archive = FALSE,
  access = "inherit",
  token = arc_token(),
  error_call = rlang::caller_env()
)
```

## Arguments

- item:

  a `PortalItem` from
  [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
  or a scalar character item ID.

- file:

  optional. A scalar character path to a local file. Supply `file` or
  `text`, not both.

- text:

  optional. A scalar character that the portal stores as a resource
  file. Requires `file_name`.

- file_name:

  optional. A scalar character name for the resource, including its
  extension, such as `"part-00000.parquet"`. By default the portal uses
  the name of `file`.

- prefix:

  optional. A scalar character folder path that the portal places the
  resource in, such as `"20260922T000626Z_6b2a"`.

- archive:

  default `FALSE`. When `TRUE`, the portal extracts an uploaded zip file
  into its folders and ignores `access`.

- access:

  default `"inherit"`. One of `"inherit"` or `"private"`. `"inherit"`
  gives the resource the same access as the item. `"private"` limits the
  resource to the item owner and administrators.

- token:

  an `httr2_token` as created by
  [`auth_code()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  or similar

- error_call:

  the caller environment to be used when propagating errors.

## Value

A list with the elements `success`, `itemId`, `owner`, and `folder`.

## Details

**\[experimental\]**

The portal adds the resource under the item owner's content, so the
signed in user does not need to own the item. `arc_add_item_resource()`
fetches the item with
[`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
to find its owner when `item` is an ID.

## References

[API
Reference](https://developers.arcgis.com/rest/users-groups-and-items/add-resources/)

## See also

Other portal item:
[`add_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md),
[`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md),
[`arc_item_data()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_data.md),
[`arc_item_resources()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_resources.md),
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

tf <- tempfile(fileext = ".parquet")
arrow::write_parquet(head(iris), tf)

arc_add_item_resource(
  "fd6e506c77de46d5ad401528f74b5d5e",
  file = tf,
  file_name = "part-00001.parquet",
  prefix = "20260922T000626Z_6b2a"
)
} # }
```
