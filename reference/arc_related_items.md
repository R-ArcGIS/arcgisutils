# Portal Item Relationships

Fetches items related to a portal item, such as the source data behind a
hosted feature service or the maps that consume it.

## Usage

``` r
arc_related_items(
  item,
  relationship_type = NULL,
  direction = "forward",
  ...,
  host = arc_host(),
  token = arc_token()
)
```

## Arguments

- item:

  a `PortalItem` from
  [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
  or a scalar character item ID.

- relationship_type:

  default `NULL`, returning every relationship type. Otherwise one of
  [`RelationshipType`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md).

- direction:

  one of
  [`RelationshipDirection`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md).
  `"forward"` returns destinations of the relationship, `"reverse"`
  returns origins.

- ...:

  these dots are for future extensions and must be empty.

- host:

  default `"https://www.arcgis.com"`. The host of your ArcGIS Portal.

- token:

  an `httr2_token` as created by
  [`auth_code()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  or similar

## Value

a `data.frame` of related item metadata. Zero rows if there are none.

## Details

The REST documentation lists the type filter as a required parameter
named `relationshipTypes`. It is actually named `relationshipType` and
is optional.

See [API
Reference](https://developers.arcgis.com/rest/users-groups-and-items/related-items/)
for more.

**\[experimental\]**

## See also

Other portal item:
[`add_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md),
[`arc_add_item_resource()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_add_item_resource.md),
[`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md),
[`arc_item_data()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_data.md),
[`arc_item_resources()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_resources.md),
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
arc_related_items("9df5e769bfe8412b8de36a2e618c7672")
#> # A data frame: 103 × 45
#>    id    owner ownerId created             modified            guid  name  title
#>  * <chr> <chr> <lgl>   <dttm>              <dttm>              <lgl> <lgl> <chr>
#>  1 ec3e… tgal… NA      2026-11-02 09:26:01 2026-12-14 07:20:03 NA    NA    "Rec…
#>  2 60fe… bet6… NA      2023-12-07 02:04:45 2023-12-10 20:46:52 NA    NA    "US …
#>  3 5c1b… mkma… NA      2025-08-16 21:31:20 2025-08-18 00:42:56 NA    NA    "Cou…
#>  4 0c75… kcap… NA      2023-05-08 22:03:05 2023-05-09 00:02:05 NA    NA    "Elk…
#>  5 e19e… Duke… NA      2026-05-11 15:51:38 2026-05-12 15:16:19 NA    NA    "MIL…
#>  6 b20f… Blue… NA      2020-09-22 19:14:51 2023-04-05 14:13:24 NA    NA    "Mid…
#>  7 6d70… jarr… NA      2024-09-20 15:10:01 2024-10-18 16:00:54 NA    NA    "Exp…
#>  8 795f… OCSt… NA      2025-10-12 17:28:16 2025-10-12 17:28:16 NA    NA    "W5A…
#>  9 98ac… dars… NA      2026-03-05 18:57:16 2026-03-05 19:04:14 NA    NA    "USA…
#> 10 dc1b… Moos… NA      2026-09-16 13:10:18 2026-10-01 15:04:04 NA    NA    "US …
#> # ℹ 93 more rows
#> # ℹ 37 more variables: type <chr>, typeKeywords <list>, description <chr>,
#> #   tags <list>, snippet <chr>, thumbnail <chr>, documentation <lgl>,
#> #   extent <list>, categories <list>, spatialReference <chr>,
#> #   accessInformation <chr>, classification <lgl>, licenseInfo <chr>,
#> #   culture <chr>, properties <list>, advancedSettings <lgl>, url <chr>,
#> #   proxyFilter <lgl>, access <chr>, size <int>, subInfo <int>, …
```
