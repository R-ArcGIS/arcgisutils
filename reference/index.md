# Package index

## Request Utilities

- [`arc_host()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_host.md)
  : Determines Portal Host
- [`arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  [`set_arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  [`unset_arc_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  [`obj_check_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  [`check_token_has_user()`](https://github.com/R-ArcGIS/arcgisutils/reference/token.md)
  : Manage authorization tokens
- [`arc_agent()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_agent.md)
  : Set user-agent for arcgisutils
- [`arc_base_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_base_req.md)
  : Generate base request
- [`arc_paginate_req()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_paginate_req.md)
  : Paginate ArcGIS Requests
- [`detect_errors()`](https://github.com/R-ArcGIS/arcgisutils/reference/detect_errors.md)
  [`report_errors()`](https://github.com/R-ArcGIS/arcgisutils/reference/detect_errors.md)
  [`catch_error()`](https://github.com/R-ArcGIS/arcgisutils/reference/detect_errors.md)
  : Detect errors in parsed json response

## Authorization

- [`auth_code()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  [`auth_client()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  [`auth_binding()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  [`auth_user()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  [`auth_key()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  [`refresh_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  [`validate_or_refresh_token()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth.md)
  : Authorization
- [`oauth_provider_arcgis()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth_shiny.md)
  [`auth_shiny()`](https://github.com/R-ArcGIS/arcgisutils/reference/auth_shiny.md)
  : Authenticate with Shiny

## Portal

- [`search_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/search_items.md)
  : Search for Portal Items
- [`search_groups()`](https://github.com/R-ArcGIS/arcgisutils/reference/search_groups.md)
  [`search_users()`](https://github.com/R-ArcGIS/arcgisutils/reference/search_groups.md)
  [`search_group_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/search_groups.md)
  : Search for Groups, Users, and Group Content
- [`arc_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item.md)
  : Portal Item Metadata
- [`arc_user()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user.md)
  : User Information
- [`arc_group()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_group.md)
  : Fetch Group Information
- [`arc_group_users()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_group_users.md)
  : List users in a group
- [`arc_item_data()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_data.md)
  : Download an Item's Data
- [`upload_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_file.md)
  : Upload a File to a Portal
- [`upload_large_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/upload_large_file.md)
  : Upload a Large File to a Portal
- [`analyze_file()`](https://github.com/R-ArcGIS/arcgisutils/reference/analyze_file.md)
  : Analyze a File for Publishing
- [`update_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_item.md)
  : Update a Portal Item
- [`update_thumbnail()`](https://github.com/R-ArcGIS/arcgisutils/reference/update_thumbnail.md)
  : Update a Portal Item's Thumbnail
- [`delete_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/delete_item.md)
  : Delete a Portal Item
- [`delete_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/delete_items.md)
  : Delete Portal Items
- [`move_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/move_items.md)
  : Move Portal Items Between Folders
- [`copy_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/copy_item.md)
  : Copy a Portal Item
- [`reassign_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/reassign_item.md)
  : Reassign a Portal Item
- [`protect_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/protect_item.md)
  [`unprotect_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/protect_item.md)
  : Protect a Portal Item
- [`share_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/share_item.md)
  [`unshare_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/share_item.md)
  : Share a Portal Item
- [`export_item()`](https://github.com/R-ArcGIS/arcgisutils/reference/export_item.md)
  : Export a Hosted Layer
- [`set_content_status()`](https://github.com/R-ArcGIS/arcgisutils/reference/set_content_status.md)
  : Set an Item's Content Status
- [`set_item_categories()`](https://github.com/R-ArcGIS/arcgisutils/reference/set_item_categories.md)
  : Assign Content Categories to Items
- [`add_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md)
  [`delete_relationship()`](https://github.com/R-ArcGIS/arcgisutils/reference/add_relationship.md)
  : Add or Delete Item Relationships
- [`arc_related_items()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_related_items.md)
  : Portal Item Relationships
- [`arc_item_resources()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_item_resources.md)
  : List a Portal Item's Resources
- [`arc_add_item_resource()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_add_item_resource.md)
  : Add a Resource to a Portal Item
- [`arc_portal_urls()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_portal_urls.md)
  : Organization's URLs
- [`arc_portal_users()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_portal_users.md)
  : Portal Users
- [`arc_user_self()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user_self.md)
  : Discover Authenticated User Metadata
- [`arc_self_meta()`](https://github.com/R-ArcGIS/arcgisutils/reference/self.md)
  [`arc_portal_self()`](https://github.com/R-ArcGIS/arcgisutils/reference/self.md)
  : Access the Portal Self Resource
- [`arc_portal_resources()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_portal_resources.md)
  : Portal File Resources
- [`arc_portal_servers()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_portal_servers.md)
  : List ArcGIS Enterprise Servers
- [`item_keyword()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_types.md)
  [`portal_item_keywords()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_types.md)
  [`portal_item_types()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_types.md)
  [`item_type()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_types.md)
  : Portal Item Types
- [`ItemAccess()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`GroupAccess()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`RelationshipDirection()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`SortOrder()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`GroupRole()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`ContentStatus()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`ExportFormat()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`MetadataFormat()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`ItemSortField()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`RelationshipType()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  [`TaskType()`](https://github.com/R-ArcGIS/arcgisutils/reference/portal_enums.md)
  : Portal enumerations
- [`arc_group_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/content.md)
  [`arc_user_content()`](https://github.com/R-ArcGIS/arcgisutils/reference/content.md)
  : Portal Content Items

## Folders

- [`arc_folder()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_folder.md)
  : List the Items in a Portal Folder
- [`arc_create_folder()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_create_folder.md)
  : Create a Portal Folder
- [`arc_rename_folder()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_rename_folder.md)
  : Rename a Portal Folder
- [`arc_delete_folder()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_delete_folder.md)
  : Delete a Portal Folder

## Scheduled Tasks

- [`arc_user_tasks()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_user_tasks.md)
  : List Scheduled Tasks
- [`arc_task()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task.md)
  : Get Scheduled Task
- [`arc_create_task()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_create_task.md)
  : Create Scheduled Task
- [`arc_task_update()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_update.md)
  : Update a Scheduled Task
- [`arc_task_enable()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_enable.md)
  : Enable a Scheduled Task
- [`arc_task_disable()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_disable.md)
  : Disable a Scheduled Task
- [`arc_task_delete()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_delete.md)
  : Delete a Scheduled Task
- [`arc_task_history()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_task_history.md)
  : List the Runs of a Scheduled Task

## Data Pipelines

- [`arc_pipeline_list()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_list.md)
  : List Data Pipeline Runs
- [`arc_pipeline_submit()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_submit.md)
  : Run a Data Pipeline
- [`arc_pipeline_run()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_run.md)
  : Get a Data Pipeline Run
- [`arc_pipeline_cancel()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_cancel.md)
  : Cancel a Data Pipeline Run
- [`arc_pipeline_results()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_pipeline_results.md)
  : Get the Results of a Data Pipeline Run

## Geometry

- [`as_bbox()`](https://github.com/R-ArcGIS/arcgisutils/reference/as_bbox.md)
  : Coerce to a bounding box
- [`determine_dims()`](https://github.com/R-ArcGIS/arcgisutils/reference/determine_dims.md)
  [`has_m()`](https://github.com/R-ArcGIS/arcgisutils/reference/determine_dims.md)
  [`has_z()`](https://github.com/R-ArcGIS/arcgisutils/reference/determine_dims.md)
  : Determine the dimensions of a geometry object
- [`determine_esri_geo_type()`](https://github.com/R-ArcGIS/arcgisutils/reference/determine_esri_geo_type.md)
  : Determine Esri Geometry type
- [`validate_crs()`](https://github.com/R-ArcGIS/arcgisutils/reference/validate_crs.md)
  : Validate CRS object

## JSON

- [`as_esri_geometry()`](https://github.com/R-ArcGIS/arcgisutils/reference/as_esri_geometry.md)
  : Create Esri JSON Geometry Objects
- [`as_features()`](https://github.com/R-ArcGIS/arcgisutils/reference/features.md)
  [`as_esri_features()`](https://github.com/R-ArcGIS/arcgisutils/reference/features.md)
  : Create Esri Features
- [`as_featureset()`](https://github.com/R-ArcGIS/arcgisutils/reference/featureset.md)
  [`as_esri_featureset()`](https://github.com/R-ArcGIS/arcgisutils/reference/featureset.md)
  : Create Esri FeatureSet Objects
- [`as_layer()`](https://github.com/R-ArcGIS/arcgisutils/reference/layer_json.md)
  [`as_layer_definition()`](https://github.com/R-ArcGIS/arcgisutils/reference/layer_json.md)
  [`as_feature_collection()`](https://github.com/R-ArcGIS/arcgisutils/reference/layer_json.md)
  : Create Esri layer objects
- [`as_extent()`](https://github.com/R-ArcGIS/arcgisutils/reference/as_extent.md)
  : Convert an object to an extent
- [`parse_esri_json()`](https://github.com/R-ArcGIS/arcgisutils/reference/parse_esri_json.md)
  : Parse Esri JSON

## Geoprocessing Services

- [`arc_form_params()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_form_params.md)
  [`as_form_params()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_form_params.md)
  : Form request parameters
- [`arc_job_status()`](https://github.com/R-ArcGIS/arcgisutils/reference/arc_job_status.md)
  : Geoprocessing Job Status
- [`new_gp_job()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_job.md)
  : Create a Geoprocessing Service Job
- [`gp_job_from_url()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_job_from_url.md)
  : Create GP Job from existing URL
- [`parse_gp_feature_record_set()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`as_gp_feature_record_set()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`parse_gp_record_set()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`as_record_set()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`as_gp_raster_layer()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`gp_linear_unit()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`as_gp_linear_unit()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`parse_gp_linear_unit()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`gp_areal_unit()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`as_gp_areal_unit()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`parse_gp_areal_unit()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`as_gp_date()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`parse_gp_date()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`as_spatial_reference()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`from_spatial_reference()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`parse_spatial_reference()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  [`from_envelope()`](https://github.com/R-ArcGIS/arcgisutils/reference/gp_params.md)
  : Geoprocessing Parameter Types

## Types

- [`as_fields()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md)
  [`infer_esri_type()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md)
  [`fields_as_ptype_df()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md)
  [`ptype_tbl()`](https://github.com/R-ArcGIS/arcgisutils/reference/field_mapping.md)
  : Esri Field Type Mapping
- [`is_date()`](https://github.com/R-ArcGIS/arcgisutils/reference/dates.md)
  [`date_to_ms()`](https://github.com/R-ArcGIS/arcgisutils/reference/dates.md)
  [`from_esri_date()`](https://github.com/R-ArcGIS/arcgisutils/reference/dates.md)
  : Date handling

## Utilities

- [`compact()`](https://github.com/R-ArcGIS/arcgisutils/reference/utilities.md)
  [`` `%||%` ``](https://github.com/R-ArcGIS/arcgisutils/reference/utilities.md)
  [`check_dots_named()`](https://github.com/R-ArcGIS/arcgisutils/reference/utilities.md)
  [`data_frame()`](https://github.com/R-ArcGIS/arcgisutils/reference/utilities.md)
  : General utility functions
- [`rbind_results()`](https://github.com/R-ArcGIS/arcgisutils/reference/rbind_results.md)
  : Combine multiple data.frames
- [`opts`](https://github.com/R-ArcGIS/arcgisutils/reference/opts.md) :
  Configuration Options
- [`arc_url_parse()`](https://github.com/R-ArcGIS/arcgisutils/reference/url.md)
  [`arc_url_type()`](https://github.com/R-ArcGIS/arcgisutils/reference/url.md)
  [`is_url()`](https://github.com/R-ArcGIS/arcgisutils/reference/url.md)
  : Parse an ArcGIS service or content URL into its components

## Requests

- [`fetch_layer_metadata()`](https://github.com/R-ArcGIS/arcgisutils/reference/fetch_layer_metadata.md)
  : Retrieve metadata
