# Portal enumerations

Closed value sets used by the Portal sharing API. Each is an
[`s7x::Enum`](https://s7x.josiah.rs/reference/Enum.html) which validates
on construction. Cast back to a character with
[`as.character()`](https://rdrr.io/r/base/character.html) and list the
allowed values with the `variants` property.

## Usage

``` r
ItemAccess(value)

GroupAccess(value)

RelationshipDirection(value)

SortOrder(value)

GroupRole(value)

ContentStatus(value)

ExportFormat(value)

MetadataFormat(value)

ItemSortField(value)

RelationshipType(value)

TaskType(value)
```

## Arguments

- value:

  a scalar character. One of the class's variants.

## Value

An object inheriting from
[`s7x::Enum`](https://s7x.josiah.rs/reference/Enum.html).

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
ItemAccess("org")
#> <arcgisutils::ItemAccess>
#>  @ value   : chr "org"
#>  @ variants: chr [1:3] "private" "org" "public"
#>  @ allow_na: logi FALSE
as.character(ItemAccess("public"))
#> [1] "public"
RelationshipType("Map2Service")@variants
#>  [1] "APIKey2Item"                 "App2DependentApp"           
#>  [3] "Area2CustomPackage"          "Area2Package"               
#>  [5] "Data2App"                    "Data2Map"                   
#>  [7] "Data2Scene"                  "Data2Survey"                
#>  [9] "Data2SurveyAddIn"            "FeatureService2WorkforceMap"
#> [11] "Item2Attachment"             "Item2Mission"               
#> [13] "Item2Report"                 "Item2Solution"              
#> [15] "Listed2ImplicitlyListed"     "Listed2Provisioned"         
#> [17] "Map2App"                     "Map2AppConfig"              
#> [19] "Map2Area"                    "Map2FeatureCollection"      
#> [21] "Map2IndoorsConfig"           "Map2Service"                
#> [23] "Map2StoryMapTheme"           "Mission2Item"               
#> [25] "MobileApp2Code"              "Notebook2WebTool"           
#> [27] "Scene2App"                   "Service2Data"               
#> [29] "Service2Layer"               "Service2Report"             
#> [31] "Service2Route"               "Service2Service"            
#> [33] "Service2Style"               "Service2Survey"             
#> [35] "Solution2Item"               "Style2Style"                
#> [37] "Survey2Data"                 "Survey2Service"             
#> [39] "SurveyAddIn2Data"            "Theme2Story"                
#> [41] "TrackView2Map"               "WebStyle2DesktopStyle"      
#> [43] "Widget2App"                  "WMA2Code"                   
#> [45] "WorkforceMap2FeatureService"

try(ItemAccess("everyone"))
#> Error in ItemAccess("everyone") : 
#>   <arcgisutils::ItemAccess> object is invalid:
#> - @value must be one of "private", "org", and "public"
```
