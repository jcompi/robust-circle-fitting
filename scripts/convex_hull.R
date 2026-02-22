conv_hull <- function(df){

  convex_indices <- chull(df)
  hpts <- c(convex_indices, convex_indices[1])
  extreme_coor <- df[hpts, ]

  poly_DBH <- sp::Polygon(extreme_coor, hole=FALSE)
  radio <- sqrt(poly_DBH@area/pi)

  return(c(0,0,radio))
}
