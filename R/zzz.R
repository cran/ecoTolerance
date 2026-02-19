# R/zzz.R

#' @keywords internal
#' @importFrom magrittr %>%
#' @importFrom dplyr filter group_by mutate summarise ungroup distinct n
#' @importFrom sf st_as_sf st_distance st_read st_set_geometry st_transform st_drop_geometry
#' @importFrom raster extract
#' @importFrom methods as
#' @importFrom stats median
NULL

utils::globalVariables(c(
  "species", "longitude", "latitude", "geometry",
  "HFTI_value", "RTI_value", "to_keep"
))