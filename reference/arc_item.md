# Portal Item Metadata

Given the unique ID of a content item, fetches the item's metadata from
a portal.

## Usage

``` r
arc_item(item_id, host = arc_host(), token = arc_token())
```

## Arguments

- item_id:

  the ID of the item to fetch. A scalar character.

- host:

  default `"https://www.arcgis.com"`. The host of your ArcGIS Portal.

- token:

  an `httr2_token` as created by
  [`auth_code()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  or similar

## Value

an object of class `PortalItem` which is a list with the item's
metadata.

## Details

See [API
Reference](https://developers.arcgis.com/rest/users-groups-and-items/item/)
for more information.

**\[experimental\]**

## See also

Other portal item:
[`add_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md),
[`arc_add_item_resource()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_add_item_resource.md),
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
arc_item("9df5e769bfe8412b8de36a2e618c7672")
#> <PortalItem<Feature Service>>
#> id: 9df5e769bfe8412b8de36a2e618c7672
#> title: USA Major Cities
#> owner: esri_dm
```
