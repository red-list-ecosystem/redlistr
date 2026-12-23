test_that("accepts different format", {

  set.seed(1)

  # sf POINTS
  pts = cbind(1:5, 1:5)
  dimnames(pts)[[1]] = letters[1:5]
  pts = data.frame(pts)
  sp_points <- st_as_sf(pts, coords = c("X1", "X2"), crs = 32755)

  expect_equal(getAOO(sp_points, 1, bottom_1pct_rule = FALSE)@AOO, 5)

  #sf POLYGONS
  poly <- list(
    st_polygon(list(cbind(c(2,4,4,1,2),c(2,3,5,4,2)))),
    st_polygon(list(cbind(c(5,4,2,5),c(2,3,2,2)))),
    st_polygon(list(cbind(c(4,4,5,10,4),c(5,3,2,5,5)))))

  poly_sf <- st_sf(id = 1:length(poly), geometry = st_sfc(poly), crs = 32755)

  expect_equal(getAOO(poly_sf, 1, jitter = F)@AOO, 21)

  #Raster
  r <- rast(nrows=10, ncols=10, crs = "+proj=utm +zone=55 +south +datum=WGS84 +units=m +no_defs")
  values(r) <- 1


  expect_equal(getAOO(r, 100)@AOO, 8)
})


test_that("minimum percent rule fails when using geocentric coordinates", {
  pts = cbind(1:5, 1:5)
  dimnames(pts)[[1]] = letters[1:5]
  pts = data.frame(pts)
  sp_points <- st_as_sf(pts, coords = c("X1", "X2"), crs = 4326)

  expect_error(getAOO(sp_points, 1))
})

test_that("AOO grid cells are square with cell_size dimensions and area", {
  cell_size <- 2000

  expect_square_cells <- function(grid, size) {
    expect_equal(as.numeric(st_area(grid)), rep(size^2, nrow(grid)))
    bboxes <- lapply(st_geometry(grid), st_bbox)
    expect_equal(vapply(bboxes, function(b) unname(b["xmax"] - b["xmin"]), numeric(1)), rep(size, nrow(grid)))
    expect_equal(vapply(bboxes, function(b) unname(b["ymax"] - b["ymin"]), numeric(1)), rep(size, nrow(grid)))
  }

  # Distribution smaller than a single cell (issue #40)
  small_pts <- st_as_sf(
    data.frame(easting = c(498039, 498471), northing = c(221888, 222409)),
    coords = c("easting", "northing"),
    crs = 27700
  )
  aoo_small <- getAOO(small_pts, cell_size = cell_size, jitter = 0, bottom_1pct_rule = FALSE)
  expect_equal(aoo_small@AOO, 1)
  expect_square_cells(aoo_small@grid, cell_size)

  # Single point (zero-width/height extent)
  aoo_single <- getAOO(small_pts[1, ], cell_size = cell_size, jitter = 0, bottom_1pct_rule = FALSE)
  expect_equal(aoo_single@AOO, 1)
  expect_square_cells(aoo_single@grid, cell_size)

  # Extent larger than cell_size that is not a multiple of cell_size (with and without jitter)
  rect_pts <- st_as_sf(
    data.frame(easting = c(498000, 503000), northing = c(220000, 223000)),
    coords = c("easting", "northing"),
    crs = 27700
  )
  aoo_rect <- getAOO(rect_pts, cell_size = cell_size, jitter = 0, bottom_1pct_rule = FALSE)
  expect_square_cells(aoo_rect@grid, cell_size)

  set.seed(42)
  aoo_jittered <- getAOO(rect_pts, cell_size = cell_size, jitter = 1, n_jitter = 5, bottom_1pct_rule = FALSE)
  expect_square_cells(aoo_jittered@grid, cell_size)

  # SpatRaster with extent not a multiple of cell_size
  r <- rast(nrows = 10, ncols = 10, crs = "+proj=utm +zone=55 +south +datum=WGS84 +units=m +no_defs")
  values(r) <- 1
  aoo_rast <- getAOO(r, cell_size = 100, jitter = 0)
  expect_square_cells(aoo_rast@grid, 100)

  # Invalid cell_size values fail with validation error
  expect_error(getAOO(small_pts, cell_size = Inf), "positive finite")
  expect_error(getAOO(small_pts, cell_size = 0), "positive finite")
  expect_error(getAOO(small_pts, cell_size = -1), "positive finite")
  expect_error(getAOO(small_pts, cell_size = NA), "positive finite")
})
