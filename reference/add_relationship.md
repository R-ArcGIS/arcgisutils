# Add or Delete Item Relationships

`add_relationship()` creates a relationship from an origin item to a
destination item. `delete_relationship()` removes one.

## Usage

``` r
add_relationship(
  origin,
  destination,
  relationship_type,
  ...,
  user = NULL,
  token = arc_token(),
  error_call = rlang::caller_env()
)

delete_relationship(
  origin,
  destination,
  relationship_type,
  ...,
  user = NULL,
  token = arc_token(),
  error_call = rlang::caller_env()
)
```

## Arguments

- origin:

  a `PortalItem` from
  [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
  or a scalar character item ID. The origin of the relationship.

- destination:

  a `PortalItem` from
  [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
  or a scalar character item ID. The destination of the relationship.

- relationship_type:

  one of
  [`RelationshipType`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md),
  such as `"Map2Service"`.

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

## Value

A list with the element `success`.

## Details

**\[experimental\]**

Only the owner of `origin` or an administrator can add or delete its
relationships. You can delete only the relationships you created.
[`arc_related_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_related_items.md)
lists the relationships an item already has.

## References

- [Add Relationship API
  Reference](https://developers.arcgis.com/rest/users-groups-and-items/add-relationship/)

- [Delete Relationship API
  Reference](https://developers.arcgis.com/rest/users-groups-and-items/delete-relationship/)

## See also

Other portal item:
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
[`share_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/share_item.md),
[`update_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_item.md),
[`update_thumbnail()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_thumbnail.md),
[`upload_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_file.md),
[`upload_large_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_large_file.md)

## Examples

``` r
if (FALSE) { # \dontrun{
set_arc_token(auth_user())

map <- arc_item("a40fddbcd3fc4fadbbb50485a50c3ed0")
add_relationship(map, "b512083cd1b64e2da1d3f66dbb135956", "Map2Service")
delete_relationship(map, "b512083cd1b64e2da1d3f66dbb135956", "Map2Service")
} # }
```
