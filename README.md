# tilesr

Points, tiles, choropleths and isopleths. tilesr is the companion R package to the document *The Missing Maps: Boundaries in space* (K. W. Bridges and Claude, 2026), the third of three documents on boundaries, after *Measurements Require Categories: Boundaries in value* and *Spells, Stretches and Snaps: Boundaries in time*. You can read it online at <https://kimbridges-documents.netlify.app/missing_maps/>.

Most maps begin with points, and what happens to the points decides the kind of map: kept as points, extended into tiles, poured into areas drawn beforehand (a choropleth), or spread into a surface (an isopleth). tilesr holds the functions behind every figure in the document, so each chapter's code is only a few lines long, and they're built to be used on your own data. Tiles come from the companion package [tessellr](https://github.com/kimbridges/tessellr), which installs with tilesr.

## Install

```r
# install.packages("remotes")
remotes::install_github("kimbridges/tilesr")
```

## A first look

```r
library(tilesr)

## a few labeled points in a square, entered as text
pts <- readr::read_csv(col_names = TRUE, show_col_types = FALSE, file =
"point, x,   y,   label
 p1,    1.4, 1.8, A
 p2,    3.8, 1.3, A
 p3,    2.1, 4.6, A
 p4,    1.2, 7.9, B
 p5,    3.6, 6.4, B
 p6,    4.4, 8.8, B
 p7,    6.3, 7.2, B
 p8,    5.6, 4.1, C
 p9,    8.4, 5.6, C
 p10,   7.6, 2.1, C")

## how a tile map is built: the points, one edge, the tiles
fig_tile_basics(pts, name = "point", frame = c(0, 10, 0, 10), pair = c("p3", "p5"))

## the same idea on real data: 22 villages drawn as the four kinds of map
## (the community is kept anonymous: a local grid, invented relief)
v   <- sf::st_as_sf(villages, coords = c("x", "y"), crs = local_crs())
dem <- invented_terrain(v)
fig_points_four_ways(v, "plants", dem = dem, breaks = c(100, 150, 200, 300),
                     value_title = "Plants named", noun = c("village", "villages"))
```

## What's inside

| Group | Examples |
|----|----|
| The four kinds | `fig_four_kinds()`, `fig_tile_basics()`, `fig_points_four_ways()`, `fig_decision_tree()` |
| Getting data | `get_dem()`, `get_gbif_points()`, `get_tide_hourly()`, `get_bathymetry()`, `get_roads()` |
| Points | `match_places()`, `check_points_in_areas()`, `fig_point_map()` |
| Tiles along a line | `tiles_along_line()`, `share_in_tiles()`, `unroll_line()`, `low_water_hours()` |
| Tiles as containers | `network_tiles()`, `expected_from_covariates()`, `tile_points_by_part()`, `fig_tile_ratio()` |
| Choropleths | `summarise_in_areas()`, `sum_into_areas()`, `value_classes()`, `fig_choropleth()` |
| Isopleths | `interpolate_surface()`, `travel_time()`, `fig_isopleth()`, `fig_isochrones()` |
| Relief | `hillshade()`, `fig_relief()`, `perspective_view()`, `hachure_view()` |
| Keeping a place anonymous | `local_crs()`, `invented_areas()`, `invented_terrain()` |
| World maps | `geodesic_circles()`, `fig_world()`, `morph_projections()`, `great_circle()` |
| Fuller-style maps | `icosahedron()`, `ico_unfold()`, `ico_fit_circle()`, `fig_ico_map()` |
| The overlay | `assign_nearest()`, `class_agreement()`, `fig_overlay()` |
| Gradients | `zone_spill()`, `fig_gradient_profiles()`, `fig_profile_crosscheck()` |

`?tilesr` lists every function by group. Appendix A of the document, *The Catalog*, shows every figure with the functions that draw it and says what each function does.

## Data

Most functions read public data when they run: elevation tiles (via elevatr), GBIF occurrence records, NOAA tide gauges and bathymetry, US Census boundaries and roads, and Natural Earth. Five datasets ship with the package:

- `villages`, `twored_stops` and `seagrass_vocabulary`, from the authors' own work. `villages` keeps its community anonymous: letters for names and a local grid for positions.
- `hawaii_places`, 563 populated places from the USGS Geographic Names Information System (public domain).
- `hawaii_lichens`, 12,189 lichen records for Hawaiʻi from GBIF. Each record keeps the license of its dataset: of the 106 datasets, those holding 4,407 records are CC0, 2,032 are CC BY 4.0 and 5,750 are CC BY-NC 4.0. Cite GBIF and the datasets when you reuse the records, and don't use the CC BY-NC records commercially.

The mean annual rainfall grid of the Rainfall Atlas of Hawaiʻi isn't shipped. `hawaii_rainfall(download = TRUE)` fetches it from the Atlas once and keeps a copy for later calls. Cite Giambelluca et al. (2013), *Bulletin of the American Meteorological Society* 94: 313-316, as the Atlas asks.

## License

MIT for the code. The bundled data keep their own licenses, as listed above.
