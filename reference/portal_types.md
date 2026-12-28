# Portal Item Types

Every portal item has an associated item type. Each of those item types
have keywords which cna be used to help narrow down search further.

## Usage

``` r
item_keyword(keyword = character(0))

portal_item_keywords()

portal_item_types()

item_type(value)
```

## Arguments

- keyword:

  a scalar character of the item type keyword. See
  `portal_item_keywords()`.

- value:

  Scalar character. One of the values returned by `portal_item_types()`.

- item_type:

  a scalar character of the item type. See `portal_item_types()` for
  valid item types.

## References

[REST API
Documentation](https://developers.arcgis.com/rest/users-groups-and-items/items-and-item-types)
