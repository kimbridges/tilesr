## ---- Datasets ---------------------------------------------------------------------

#' Plant knowledge in 22 villages of a rural community
#'
#' How many plants people could name, averaged over the interviews in each of
#' 22 villages of a rural community. Children, adults and older people were
#' interviewed (53 interviews); data collection was supervised by Will
#' McClatchey and the interviews were done by university students. The
#' document's Preface draws these villages four ways.
#'
#' The community is kept anonymous. Villages are named by letter, and their
#' positions are given on a local grid in meters with an arbitrary origin
#' (use [local_crs()] where a projected coordinate reference is needed);
#' the distances between villages are the study's (fitted to about 0.5 km).
#' `district` gives the administrative district each village lies in; the
#' districts' real borders aren't included. [invented_areas()] draws
#' stand-in borders and [invented_terrain()] a stand-in relief.
#'
#' @format A data frame with 22 rows and 9 columns:
#' \describe{
#'   \item{village}{Village letter, A to V, from north to south.}
#'   \item{x, y}{Position on a local grid (meters east and north of an arbitrary origin).}
#'   \item{district}{Administrative district, 1 to 4.}
#'   \item{plants}{Mean number of plants named per interview in the village.}
#'   \item{n_interviews}{Number of interviews.}
#'   \item{children, adults, older}{Mean for each age group (`NA` where the group was not interviewed).}
#' }
#' @source Plant-knowledge interviews; data collection supervised by Will McClatchey.
#' @examples
#' summary(villages$plants)
#' tapply(villages$plants, villages$district, mean)
"villages"

#' TwoRed's fuel stops across North America
#'
#' Every fuel purchase of TwoRed, a Smart car, on long drives across North
#' America: 294 fills on 227 days, including four transcontinental crossings
#' and the Alaska Highway. Each record is a purchase, not a day: on about 28%
#' of fueling days there was more than one fill. Places come from the city and
#' state in the fuel log, matched to a hand-built gazetteer, corrected
#' entries and offline city lists, with the last 116 cities from a geocoding
#' service checked against the state the log names.
#'
#' @format A data frame with 294 rows and 5 columns:
#' \describe{
#'   \item{date}{Date of the purchase.}
#'   \item{city, state}{Place as written in the log (state or province postal code).}
#'   \item{lon, lat}{Position of the city, decimal degrees (WGS 84).}
#' }
#' @source Kim Bridges, fuel logs of TwoRed; see the document *Smart Car*,
#'   chapter "Two constellations" (kimbridges-documents).
#' @examples
#' records_per(twored_stops$date)$share_multi
"twored_stops"

#' A word list for coding seagrass habitat notes
#'
#' Five facets of a seagrass record's habitat, each with codes and the
#' regular expressions that find them in free text: setting (tidepool,
#' wave-exposed, bay or estuary, flat or marsh or meadow), substrate (rock,
#' cobble or gravel, sand, mud), zone (mid-high intertidal, low intertidal,
#' subtidal), condition (drift, attached) and associated algae. Used with
#' [code_text()]; copy and edit it for other habitats.
#'
#' @format A named list of five facets, each a named list of patterns.
#' @source Written for the document *The Missing Maps* (chapter 4) from the
#'   habitat text of GBIF seagrass records, California to Washington.
#' @examples
#' names(seagrass_vocabulary)
#' seagrass_vocabulary$Condition
"seagrass_vocabulary"

#' Lichen records of the Hawaiian Islands
#'
#' Hawaiʻi lichen occurrence records from GBIF, in two layers. `"coordinates"`:
#' the records published with coordinates, each with a radius (its stated
#' uncertainty, or else the median stated radius for its kind of locality
#' description; `Inf` where the description names no place, only the state or
#' only an island). `"georeferenced"`: records published without coordinates
#' that were placed from their locality text for the lichen report, each with
#' a calibrated radius. Used in chapter 4 of *The Missing Maps* to count
#' collecting sites in tiles.
#'
#' @format A data frame with 12,189 rows and 15 columns:
#' \describe{
#'   \item{key}{GBIF occurrence key.}
#'   \item{layer}{`"coordinates"` or `"georeferenced"`.}
#'   \item{lon, lat}{Position, decimal degrees (WGS 84).}
#'   \item{radius_m}{Uncertainty radius, meters.}
#'   \item{radius_stated}{Was the radius stated with the record (or by the georeferencing)?}
#'   \item{precision_class}{Kind of locality description, 0 (none) to 6 (most specific), for the coordinates layer.}
#'   \item{year}{Year of collection or observation.}
#'   \item{scientificName, basisOfRecord, institutionCode, datasetKey, recordedBy}{As in GBIF.}
#'   \item{locality}{Locality text (GBIF `locality`, else `verbatimLocality`).}
#'   \item{island}{Island.}
#' }
#'   The median radius per precision class is in `attr(, "class_median_radius_m")`.
#' @source GBIF.org occurrence records, downloaded for the lichen report of
#'   Kim Bridges (working table of 2026-12-05); georeferencing of 2026-12-08.
#'   Each record keeps the license of its dataset (see `datasetKey` on GBIF):
#'   of the 106 datasets, those holding 4,407 records are CC0, 2,032 are
#'   CC BY 4.0 and 5,750 are CC BY-NC 4.0. Cite GBIF and the datasets when
#'   reusing the records, and don't use the CC BY-NC records commercially.
#' @examples
#' table(hawaii_lichens$layer)
"hawaii_lichens"

#' Populated places of the Hawaiian Islands
#'
#' Towns and villages of Hawaiʻi from the US Geological Survey's Geographic
#' Names Information System (GNIS), feature class "Populated Place". Used in
#' chapter 4 of *The Missing Maps* to draw tiles around towns.
#'
#' @format A data frame with 563 rows: `feature_id`, `name`, `county`, `lon`, `lat`.
#' @source USGS GNIS Domestic Names, Hawaii (file of 2026-11-02). Public domain.
#' @examples
#' head(hawaii_places)
"hawaii_places"
