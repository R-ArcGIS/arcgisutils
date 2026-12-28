# Share a Portal Item

Sets the access level of an item and optionally shares it with groups.

## Usage

``` r
share_item(
  item,
  access = "private",
  groups = NULL,
  confirm_item_control = FALSE,
  ...,
  user = NULL,
  host = arc_host(),
  token = arc_token()
)

unshare_item(
  item,
  groups = NULL,
  ...,
  user = NULL,
  host = arc_host(),
  token = arc_token()
)
```

## Arguments

- item:

  a `PortalItem` from
  [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
  or a scalar character item ID.

- access:

  one of `"private"`, `"org"`, or `"public"`.

- groups:

  optional. A character vector of group IDs or a list of `PortalGroup`
  objects from
  [`arc_group()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_group.md).

- confirm_item_control:

  default `FALSE`. Set to `TRUE` to share with groups that have item
  update capability.

- ...:

  these dots are for future extensions and must be empty.

- user:

  the username that owns `item`. Taken from `item` when it is a
  `PortalItem`.

- host:

  default `"https://www.arcgis.com"`. The host of your ArcGIS Portal.

- token:

  an `httr2_token` as created by
  [`auth_code()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  or similar

## Value

The item ID, invisibly.

## Details

The REST API expresses access as independent `everyone` and `org` flags.
`access` maps onto them so that invalid combinations cannot be
expressed.

Groups the item could not be shared with are reported as a warning.

See [API
Reference](https://developers.arcgis.com/rest/users-groups-and-items/share-item-as-item-owner/)
for more.

**\[experimental\]**

## See also

Other portal item:
[`add_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md),
[`arc_add_item_resource()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_add_item_resource.md),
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
[`update_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_item.md),
[`update_thumbnail()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_thumbnail.md),
[`upload_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_file.md),
[`upload_large_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_large_file.md)

## Examples

``` r
if (FALSE) { # \dontrun{
item <- arc_item("9df5e769bfe8412b8de36a2e618c7672")

share_item(item, "org")
share_item(item, "private", groups = "4774c1c2b79046f285b2e86e5a20319e")
unshare_item(item)
} # }
```
