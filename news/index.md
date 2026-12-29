# Changelog

## arcgisutils 0.7.0

- [`arc_user_tasks()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user_tasks.md),
  [`arc_create_task()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_create_task.md),
  and
  [`arc_task_update()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_update.md)
  accept the `"RunDataPipeline"` task type, which runs a data pipeline
  on a schedule, and validate `type` with the new `TaskType` enum

- Adds data pipeline functions:
  [`arc_pipeline_list()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_list.md)
  lists runs,
  [`arc_pipeline_submit()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_submit.md)
  starts a run of a data pipeline item and
  [`arc_pipeline_run()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_run.md)
  gets one run, both as a `PipelineRun` object,
  [`arc_pipeline_cancel()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_cancel.md)
  cancels a run, and
  [`arc_pipeline_results()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_results.md)
  gets the outcome of a run.
  [`arc_pipeline_run()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_run.md),
  [`arc_pipeline_cancel()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_cancel.md),
  and
  [`arc_pipeline_results()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_results.md)
  take a `PipelineRun` or a run ID

- Adds
  [`arc_item_resources()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_resources.md),
  which lists the files in an item’s resources folder and needs no token
  for public items, and
  [`arc_add_item_resource()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_add_item_resource.md),
  which uploads a file or text to it

- [`update_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_item.md)
  gains arguments for thumbnails, metadata, extent, spatial reference,
  credits, license, culture, classification, properties, item data,
  URLs, categories, application images, copy permission, clearing empty
  fields, and asynchronous uploads. Adds the `MetadataFormat` enum

- [`export_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/export_item.md)
  validates `export_format` with the new `ExportFormat` enum
  <https://github.com/R-ArcGIS/arcgisutils/issues/105>

- [`item_type()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_types.md)
  and
  [`portal_item_types()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_types.md)
  now accept `"Parquet Feature Layer"`

- Adds scheduled task functions:
  [`arc_user_tasks()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user_tasks.md)
  lists the signed in user’s tasks,
  [`arc_task()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task.md)
  gets one task,
  [`arc_create_task()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_create_task.md)
  creates a task,
  [`arc_task_update()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_update.md)
  replaces a task’s settings,
  [`arc_task_disable()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_disable.md)
  and
  [`arc_task_enable()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_enable.md)
  pause and resume a task,
  [`arc_task_delete()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_delete.md)
  deletes a task, and
  [`arc_task_history()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_history.md)
  lists a task’s past runs

- Adds folder functions:
  [`arc_create_folder()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_create_folder.md)
  creates a folder,
  [`arc_rename_folder()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_rename_folder.md)
  renames one,
  [`arc_delete_folder()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_delete_folder.md)
  deletes one and its items, and
  [`arc_folder()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_folder.md)
  lists the items in a folder
  <https://github.com/R-ArcGIS/arcgis/issues/61>

- Adds
  [`search_groups()`](https://github.com/R-ArcGIS/arcgisutils/reference/search_groups.md),
  [`search_users()`](https://github.com/R-ArcGIS/arcgisutils/reference/search_groups.md),
  and
  [`search_group_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/search_groups.md),
  which search a portal for groups, users, and the items shared with one
  group <https://github.com/R-ArcGIS/arcgis/issues/61>

- Adds
  [`add_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md)
  and
  [`delete_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md),
  which create and remove relationships between items,
  [`set_content_status()`](https://github.com/R-ArcGIS/arcgisutils/reference/set_content_status.md),
  which marks an item as authoritative or deprecated, and
  [`set_item_categories()`](https://github.com/R-ArcGIS/arcgisutils/reference/set_item_categories.md),
  which assigns content categories to items. Adds the `ContentStatus`
  enum <https://github.com/R-ArcGIS/arcgis/issues/61>

- Adds item lifecycle functions:
  [`update_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_item.md)
  changes metadata or replaces the file,
  [`delete_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/delete_item.md)
  deletes one item,
  [`move_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/move_items.md)
  moves items between folders,
  [`copy_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/copy_item.md)
  copies an item,
  [`reassign_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/reassign_item.md)
  transfers ownership,
  [`protect_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/protect_item.md)
  and
  [`unprotect_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/protect_item.md)
  guard against deletion, and
  [`update_thumbnail()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_thumbnail.md)
  replaces the thumbnail <https://github.com/R-ArcGIS/arcgis/issues/61>

- Adds
  [`analyze_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/analyze_file.md),
  which derives the publish parameters for a CSV, Excel, shapefile,
  GeoPackage, GeoJSON, or service definition file, and
  [`export_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/export_item.md),
  which exports a hosted layer to a file item
  <https://github.com/R-ArcGIS/arcgis/issues/61>

- Adds
  [`upload_large_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_large_file.md),
  which uploads a file in parts for files too large for
  [`upload_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_file.md),
  and deletes the partial item if the upload fails
  <https://github.com/R-ArcGIS/arcgis/issues/61>

- Shiny authentication now identifies the signed-in user by their user
  ID instead of the organization ID.

- Shiny login and refresh accept ArcGIS token responses that omit
  `token_type`. This integration now requires shinyOAuth 0.6.0 or later.

- `arc_gp_job` gains `submit_path` and `results_path`, so services that
  are not `GPServer` endpoints can use it. A tile export submits to
  `exportTiles` and reads its download URL off the job resource, and no
  longer needs a parallel job class of its own.

- `arc_gp_job$await()` gains a `timeout` argument, defaulting to `Inf`.

- `arc_gp_job$token` returns the token the job was created with, for
  follow up requests such as downloading a result.

- [`rbind_results()`](https://github.com/R-ArcGIS/arcgisutils/reference/rbind_results.md)
  fills missing columns with `NA` when it uses `data.table`. Binding
  results with different columns failed when `data.table` was installed
  and `collapse` was not.

- [`rbind_results()`](https://github.com/R-ArcGIS/arcgisutils/reference/rbind_results.md)
  now binds the geometry column separately from the attribute columns
  when the inputs are `sf`. This fixes two bugs that only appeared with
  the `collapse` backend: the result kept the first element’s bounding
  box rather than the bounding box of the combined geometry, and binding
  failed outright when the pieces’ geometry classes differed, for
  example `LINESTRING` with `MULTILINESTRING`.

- Adds
  [`as_bbox()`](https://github.com/R-ArcGIS/arcgisutils/reference/as_bbox.md)
  which coerces an extent to a
  \[[`wk::rct()`](https://paleolimbot.github.io/wk/reference/rct.html)\].
  It accepts a `wk_rct`, an `sf` `bbox`, a length four numeric, or any
  geometry
  [`wk::wk_bbox()`](https://paleolimbot.github.io/wk/reference/wk_bbox.html)
  understands, and reprojects when a different `crs` is requested.

- [`fetch_layer_metadata()`](https://github.com/R-ArcGIS/arcgisutils/reference/fetch_layer_metadata.md)
  gains `path` and `query` arguments, passed through to
  [`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md),
  so sub-resources can be fetched without assembling a URL by hand.

- Adds
  [`upload_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_file.md)
  which uploads a local file to a portal as a new content item.

- Adds
  [`delete_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/delete_items.md)
  which deletes portal items.

- [`portal_item_types()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_types.md)
  no longer returns `"Layer"` and `"Pro Map"` twice.

- [`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md)
  retries transient failures. Both HTTP status codes and Esri error
  codes in a `200` body of `429`, `500`, `502`, `503`, and `504` are
  retried, as are connection failures. Controlled by `max_tries` and the
  `arcgis.retries` option
  <https://github.com/R-ArcGIS/arcgisutils/issues/43>

- Replaces deprecated functions.

- Fixes a bug where `sf` objects were assumed to have geometry in the
  last column position.

- Adds `arcgis.req_headers` option. If provided, the headers will be
  injected into all requested from
  [`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md)
  <https://github.com/R-ArcGIS/arcgisutils/issues/94>

- [`from_spatial_reference()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  gracefully handles `NA` and `NULL`
  <https://github.com/R-ArcGIS/arcgisutils/issues/95>

- Fixes a bug where feature collections generated an invalid Object ID
  field for 0-row inputs

- Fixes a duplicated `joined` query parameter in
  [`arc_group_users()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_group_users.md)

- Exports
  [`report_errors()`](https://github.com/R-ArcGIS/arcgisutils/reference/detect_errors.md),
  the warning-level counterpart to
  [`detect_errors()`](https://github.com/R-ArcGIS/arcgisutils/reference/detect_errors.md)
  <https://github.com/R-ArcGIS/arcgisutils/issues/39>

- [`obj_check_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  names the `auth_*` functions and
  [`set_arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  when given an invalid token
  <https://github.com/R-ArcGIS/arcgisutils/issues/37>

- [`arc_user_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/content.md)
  and
  [`arc_group_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/content.md)
  gain `page_size`, `max_pages`, and `.progress`
  <https://github.com/R-ArcGIS/arcgisutils/issues/77>

- [`arc_paginate_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_paginate_req.md)
  now enforces the documented `page_size` bounds. They were passed
  positionally into `...` and silently ignored

- [`is_url()`](https://github.com/R-ArcGIS/arcgisutils/reference/url.md)
  reports errors against its caller rather than an unused positional
  argument

- [`arc_user()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user.md)
  parses `lastLogin` and `emailStatusDate`, and returns `groups` as a
  tbl with parsed dates, matching
  [`arc_user_self()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user_self.md)
  <https://github.com/R-ArcGIS/arcgisutils/issues/75>

- Unsupported columns now report `cannot be converted into EsriJSON`
  naming the column and its type.
  [`as_fields()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md)
  aborted first with `row names contain missing values`, making that
  message unreachable
  <https://github.com/R-ArcGIS/arcgisutils/issues/49>

- [`rbind_results()`](https://github.com/R-ArcGIS/arcgisutils/reference/rbind_results.md)
  combines zero column `data.frame`s, which arise when a query asks for
  no fields <https://github.com/R-ArcGIS/arcgislayers/issues/248>

- [`as_layer_definition()`](https://github.com/R-ArcGIS/arcgisutils/reference/layer_json.md)
  derives a simple renderer from the geometry type when `drawing_info`
  is not supplied. Layers published without one had data and a correct
  extent but drew nothing
  <https://github.com/R-ArcGIS/arcgislayers/issues/278>

- Adds
  [`share_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/share_item.md)
  and
  [`unshare_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/share_item.md)
  to set an item’s access level and share it with groups. A published
  item previously could not be shared from R

- Adds
  [`arc_related_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_related_items.md)
  to fetch items related to a portal item
  <https://github.com/R-ArcGIS/arcgislayers/issues/204>

- Adds `s7x` backed enumerations for portal value sets: `ItemAccess`,
  `GroupAccess`, `RelationshipType`, `RelationshipDirection`,
  `SortOrder`, `GroupRole`, and `ItemSortField`

- [`as_fields()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md)
  maps `logical` columns to `esriFieldTypeSmallInteger`. An all-`NA`
  column is `logical` in R and previously aborted with
  `row names contain missing values`
  <https://github.com/R-ArcGIS/arcgisutils/issues/83>

- `arc_gp_job$await()` reports failed and cancelled jobs instead of
  erroring with `unused argument`
  <https://github.com/R-ArcGIS/arcgisutils/issues/88>

- `arc_gp_job$cancel()` no longer assigns to the read-only `status`
  active binding

- [`as_featureset()`](https://github.com/R-ArcGIS/arcgisutils/reference/featureset.md)
  returns an integer `wkid` instead of a double that serialized as
  `4326.0`. Requires serde_esri 1.0
  <https://github.com/R-ArcGIS/arcgisutils/issues/87>

## arcgisutils 0.6.0

CRAN release: 2026-07-10

### New Features

- [`arc_user_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/content.md)
  now defaults `user` to the authenticated user via
  [`arc_user_self()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user_self.md)
- [`arc_user_self()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user_self.md)
  returns a `PortalUser` object (subclass of `list`)
- `arc_gp_job` R6 object gains a `messages()` method to return the
  geoprocessing messages

### Fixed

- Fixes
  [`as_esri_features()`](https://github.com/R-ArcGIS/arcgisutils/reference/features.md)
  to retain `null` values closes
  <https://github.com/R-ArcGIS/arcgisutils/issues/91>
- Fixes
  [`as_form_params()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_form_params.md)
  double-encoding string scalars; elements that are already a single
  character string are passed through as-is instead of being wrapped in
  [`yyjsonr::write_json_str()`](https://coolbutuseless.github.io/package/yyjsonr/reference/write_json_str.html)

### Changed

- Bumped extendr to v0.9.0

## arcgisutils 0.5.0

CRAN release: 2026-03-04

- [`from_spatial_reference()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  handles CRS WKIDs from the ESRI authority
- Adds
  [`from_envelope()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  and
  [`from_spatial_reference()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  to handle processing lists that represent an Esri Envelope and Esri
  SpatialReference object converting them into sf `bbox` objects
- Adds
  [`auth_shiny()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth_shiny.md)
  and
  [`oauth_provider_arcgis()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth_shiny.md)
  to support authentication in a Shiny application.
  [`{shinyOAuth}`](https://github.com/lukakoning/shinyOAuth/) is now a
  suggested package <https://github.com/R-ArcGIS/arcgisutils/pull/82>
- Adds
  [`gp_job_from_url()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_job_from_url.md)
  which creates a new `arc_gp_job` from a given URL

## arcgisutils 0.4.0

CRAN release: 2025-09-18

- Adds
  [`arc_portal_servers()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_portal_servers.md)
  to list all federated servers in your ArcGIS Enterprise portal
- Adds
  [`arc_portal_resources()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_portal_resources.md)
  to list all file resources for a given portal ID
- Adds
  [`arc_portal_users()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_portal_users.md)
  to list all users in a provided portal
- Adds `search_item()` to search for content items with automatic
  pagination.
- Adds
  [`arc_user_self()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user_self.md)
  to return metadata for the authenticated user
- Adds
  [`arc_group_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/content.md)
  and
  [`arc_user_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/content.md)
  to fetch user and group content listings
- Adds
  [`arc_paginate_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_paginate_req.md)
  to automatically apply pagination to requests
- Adds support for parsing and creating geoprocessing service json see
  [`?gp_params`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
- Adds Geoprocessing Service support via new S7 classes:
  - `arc_gp_job`, `arc_job_status`, and `arc_form_params`
- Adds S7 and R6 as dependencies
- Adds
  [`data_frame()`](https://github.com/R-ArcGIS/arcgisutils/reference/utilities.md)
  utility function which adds the `tbl` class to a `data.frame` for
  pretty tibble printing without requiring the tibble dependency.
- Adds new experimental functions for parsing urls
  [`arc_url_parse()`](https://github.com/R-ArcGIS/arcgisutils/reference/url.md),
  [`arc_url_type()`](https://github.com/R-ArcGIS/arcgisutils/reference/url.md),
  and
  [`is_url()`](https://github.com/R-ArcGIS/arcgisutils/reference/url.md)
  h/t [@elipousson](https://github.com/elipousson)
- Adds new experimental functions for working with a portal’s sharing
  API
  [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md),
  [`arc_group()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_group.md),
  [`arc_user()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user.md),
  [`arc_item_data()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_data.md),
  [`arc_portal_urls()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_portal_urls.md)
- Validate `token` in
  [`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md)

#### Deprecations

- Deprecates
  [`arc_self_meta()`](https://github.com/R-ArcGIS/arcgisutils/reference/self.md)
  in favor of
  [`arc_portal_self()`](https://github.com/R-ArcGIS/arcgisutils/reference/self.md)—the
  functions are identical.
- [`ptype_tbl()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md)
  has been deprecated in favor of
  [`fields_as_ptype_df()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md).
- [`infer_esri_type()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md)
  has been deprecated in favor of
  [`as_fields()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md).

### Breaking changes:

- `get_ptype()` has been removed from the public API.
- `remote_ptype_tbl()` has been removed removing the `dbplyr`
  dependency.

## arcgisutils 0.3.2

- Addresses a bug where NA values were being returned incorrectly
  <https://github.com/R-ArcGIS/arcgisutils/issues/56>
- Addresses a bug when row-binding inconsistent columns with collapse
  <https://github.com/R-ArcGIS/arcgisutils/issues/54>

## arcgisutils 0.3.1

CRAN release: 2024-09-26

- addresses a bug where integers were encoded as floats. This caused a
  problem for using `update_features()` and specifying the OID field

## arcgisutils 0.3.0

CRAN release: 2024-05-09

- All geometry conversion functions:
  [`as_esri_geometry()`](https://github.com/R-ArcGIS/arcgisutils/reference/as_esri_geometry.md),
  [`as_esri_features()`](https://github.com/R-ArcGIS/arcgisutils/reference/features.md),
  [`as_esri_featureset()`](https://github.com/R-ArcGIS/arcgisutils/reference/featureset.md),
  [`as_features()`](https://github.com/R-ArcGIS/arcgisutils/reference/features.md)
  and
  [`as_featureset()`](https://github.com/R-ArcGIS/arcgisutils/reference/featureset.md)
  have been rewritten from the ground up using Rust and extendr.
  - `arcgisutils` now requires Rust to build from source
  - `jsonify` is moved to Suggests
  - `as_geometry()` is no longer exported
  - `...` argument is removed
- [`auth_key()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  is added to support authorization with an API key for ArcGIS
  Developers accounts
- [`catch_error()`](https://github.com/R-ArcGIS/arcgisutils/reference/detect_errors.md)
  is a new function which parses a string and catches the error as an
  object. This is useful when processing multiple responses at once.
- [`rbind_results()`](https://github.com/R-ArcGIS/arcgisutils/reference/rbind_results.md)
  is a new helper function that combines a list of results as
  efficiently as possible.
- [`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md)
  gains two new arguments `path` and `query` which allows you to add
  query parameters and paths to the generated base request
- [`arc_self_meta()`](https://github.com/R-ArcGIS/arcgisutils/reference/self.md)
  is a new function to provide access to the
  [`/self`](https://developers.arcgis.com/rest/users-groups-and-items/portal-self.htm)
  endpoint. Closes
  [\#32](https://github.com/R-ArcGIS/arcgisutils/issues/32)
- Null geometries are parsed into empty Geometry Collections using
  [`sf::st_geometrycollection()`](https://r-spatial.github.io/sf/reference/st.html)
  Fixed [\#168](https://github.com/R-ArcGIS/arcgislayers/issues/168)
- When Esri JSON contains 0 features,
  [`parse_esri_json()`](https://github.com/R-ArcGIS/arcgisutils/reference/parse_esri_json.md)
  will create an empty `data.frame` with the fields that are returned
  with the appropriate R type.

## arcgisutils 0.2.0

CRAN release: 2024-02-22

- [`parse_esri_json()`](https://github.com/R-ArcGIS/arcgisutils/reference/parse_esri_json.md)
  will return an empty `data.frame` in the presence of empty results an
  error. If an error is present, the error is reported

- Breaking change to how authorization tokens are handled

  - Tokens are now stored in internal environment `token_env`
  - `set_auth_token()` removed in favor of
    [`set_arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  - [`set_arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
    allows for multiple named keys which are set to the `token_env`
  - [`arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
    fetches tokens directly from the `token_env`
  - [`unset_arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
    removes tokens from `token_env`
  - intended to be used with
    [`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md)

- [`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md)
  is introduce creating a standardized way to making base httr2 request
  objects.

  - <https://github.com/R-ArcGIS/arcgisutils/pull/19>

- httr2 must be \>= 1.0.0 now

- New function
  [`arc_agent()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_agent.md)
  is added to set a package specific user agent

- [`fetch_layer_metadata()`](https://github.com/R-ArcGIS/arcgisutils/reference/fetch_layer_metadata.md)
  now puts `f=json` in the url instead of the request body

  - accepts `NULL` tokens
  - uses `req_auth_bearer_token()` to include token in header
  - <https://github.com/R-ArcGIS/arcgisutils/pull/8>

- Define
  [`arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  to get “ARCGIS_TOKEN” environment variable. This ensures that empty
  strings do not cause HTTP 498 “invalid token” error by returning
  `NULL` in stead of an empty string.
  ([\#6](https://github.com/R-ArcGIS/arcgisutils/pull/6))
  [@kbvernon](https://github.com/kbvernon)

## arcgisutils 0.1.1

CRAN release: 2024-01-17

- fix failing tests on oldrel. Use as.POSIXct.character instead of
  numeric
- fix typo in description

## arcgisutils 0.1.0

CRAN release: 2024-01-11

- Initial release
