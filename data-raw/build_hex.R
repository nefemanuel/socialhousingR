# The hexagon layout behind sh_map(shape = "hex"): one hexagon of the same
# size for each local authority of May 2024, regions kept in one piece.
# Made once with the hexmap package by Mitchell O'Hara-Wild and Emi Tanaka
# (https://github.com/mitchelloharawild/hexmap) and kept as the centres of
# the hexagons, in metres on "+proj=laea +lat_0=52.85 +lon_0=-2.3".
# Run again when the boundaries in sh_boundaries() change.
#
# remotes::install_github("mitchelloharawild/hexmap")
library(socialhousingR)
library(sf)
library(hexmap)

set.seed(2026)   # hexmap places some hexagons at random
hexes <- hexmap(sh_boundaries(), layout_shape(region_name), gap = 0)
centre <- st_coordinates(st_centroid(st_geometry(hexes)))

write.csv(data.frame(la_code = hexes$la_code, x = round(centre[, 1]), y = round(centre[, 2])),
          "inst/extdata/hex_la.csv", row.names = FALSE)
# The distance from the centre of a hexagon to a corner, used in hex_layout():
sqrt(sum((st_coordinates(hexes)[1, 1:2] - centre[1, ])^2))   # 13174.79
