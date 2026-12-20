#' tilesr: the four kinds of map
#'
#' The functions follow the document *The Missing Maps: Boundaries in space*
#' (Bridges and Claude, 2026), the third of three documents on boundaries.
#' Most maps begin with points, and what happens to the points decides the
#' kind of map: kept as points, extended into tiles, poured into areas drawn
#' beforehand (a choropleth), or spread into a surface (an isopleth).
#'
#' The functions come in groups, roughly in the order of the chapters:
#' \describe{
#'   \item{Getting data}{[get_dem()], [get_admin_areas()], [get_gbif_points()], [get_tide_hourly()], [get_bathymetry()]}
#'   \item{Places and frames}{[utm_crs()], [study_hull()], [equal_area_crs()]}
#'   \item{The four kinds}{[fig_points_four_ways()], [fig_four_kinds()], [fig_decision_tree()], [schematic_points()],
#'     [tile_labeled_points()], [fig_tile_basics()],
#'     [schematic_districts()], [schematic_frame()], [schematic_items()]}
#'   \item{Points (ch. 2)}{[match_places()], [check_points_in_areas()], [records_per()], [fig_point_map()]}
#'   \item{Tiles along a line (ch. 3)}{[line_network()], [tiles_along_line()], [share_in_tiles()], [compare_to_expected()],
#'     [unroll_line()], [along_line_distance()], [fig_line_tiles()], [fig_unrolled()], [low_water_hours()], [sun_times()], [fig_tide_hours()]}
#'   \item{Tiles and their containers (ch. 4)}{[street_network()], [network_tiles()], [hex_tiles()], [distance_raster()],
#'     [raster_cells()], [expected_from_covariates()], [tile_points_by_part()], [dissimilarity_null()], [fig_tile_ratio()],
#'     [fig_line_vs_network()], [records_to_sites()], [raster_land()], [get_roads()],
#'     [hawaii_rainfall()], [fig_expectation_ladder()], [fig_group_shares()], [code_text()], [tile_profiles()], [profile_reliability()], [fig_profile_grid()]}
#'   \item{Choropleths (ch. 5)}{[summarise_in_areas()], [split_area_part()], [value_classes()], [quantile_classes()],
#'     [fig_choropleth()], [fig_count_three_ways()], [sum_into_areas()], [fig_boundary_sets()], [fig_share_bars()]}
#'   \item{Isopleths (ch. 6)}{[interpolate_surface()], [fig_isopleth()], [travel_time()], [fig_isochrones()]}
#'   \item{Relief (ch. 7)}{[prepare_dem()], [hillshade()], [fig_relief()], [perspective_view()], [hachure_view()]}
#'   \item{World maps (ch. 8)}{[geodesic_circles()], [trim_latitudes()], [fig_world()], [morph_projections()],
#'     [great_circle()], [fig_world_route()]}
#'   \item{Fuller-style maps (ch. 8)}{[icosahedron()], [ico_fit_circle()], [ico_face_of()], [ico_edge_land()], [ico_face_land()],
#'     [ico_tree()], [ico_unfold()], [ico_turn()], [ico_project()], [ico_path()], [ico_net_layers()], [fig_ico_map()]}
#'   \item{The overlay (ch. 10)}{[assign_nearest()], [class_agreement()], [fig_overlay()], [fig_sample_curve()]}
#'   \item{Gradients (ch. 11)}{[zone_spill()], [fig_gradient_profiles()], [fig_zone_spill()], [fig_gradient_coverage()],
#'     [profile_agreement()], [fig_profile_crosscheck()]}
#'   \item{Keeping a place anonymous (Preface, ch. 6)}{[local_crs()], [invented_areas()], [invented_terrain()]}
#'   \item{Data}{[villages], [twored_stops], [seagrass_vocabulary], [hawaii_lichens], [hawaii_places]}
#' }
#' Tiles themselves are built with [tessellr::tile_points()].
#'
#' A typical start:
#' \preformatted{
#' v   <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
#' dem <- invented_terrain(v)
#' fig_points_four_ways(v, "plants", dem = dem)
#' }
#'
#' @keywords internal
#' @import ggplot2
"_PACKAGE"

utils::globalVariables(c("X", "Y", "cls", "txt", "value"))
