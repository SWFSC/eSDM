library(sf)
library(shiny)
library(dplyr)

test_that("pretty_int_func handles valid and invalid geometries", {
  shiny_dir <- system.file("shiny", package = "eSDM")
  source(
    file.path(shiny_dir, "server_5_prettyPlot", "server_5_prettyPlot_funcs.R"),
    local = TRUE
  )

  valid_poly <- st_polygon(list(rbind(
    c(0, 0), c(2, 0), c(2, 2), c(0, 2), c(0, 0)
  )))
  bow_poly <- st_polygon(list(rbind(
    c(0, 0), c(2, 2), c(2, 0), c(0, 2), c(0, 0)
  )))

  sf_valid_ll <- st_sf(
    Pred = 1, geometry = st_sfc(valid_poly, crs = 4326), agr = "constant"
  )
  sfc_valid_ll <- st_sfc(valid_poly, crs = 4326)
  range_ll <- pretty_range_poly_func(c(-1, 3, -1, 3), st_crs(4326))

  expect_equal(
    pretty_int_func(sf_valid_ll, range_ll, "selected predictions"),
    sf_valid_ll
  )
  expect_equal(
    pretty_int_func(sfc_valid_ll, range_ll, "study area polygon"),
    sfc_valid_ll
  )

  range_far <- pretty_range_poly_func(c(10, 12, 10, 12), st_crs(4326))
  expect_error(
    pretty_int_func(sf_valid_ll, range_far, "selected predictions"),
    class = "shiny.silent.error",
    regexp = "None of the geometry of the selected predictions"
  )

  sf_bow_ll <- st_sf(
    Pred = 1, geometry = st_sfc(bow_poly, crs = 4326), agr = "constant"
  )
  expect_error(
    pretty_int_func(sf_bow_ll, range_ll, "selected predictions"),
    class = "shiny.silent.error",
    regexp = "geometry of the selected predictions is invalid"
  )

  sfc_bow_proj <- st_sfc(bow_poly, crs = 3857)
  range_proj_partial <- pretty_range_poly_func(
    c(0.5, 3, -1, 3), st_crs(3857)
  )
  expect_error(
    pretty_int_func(sfc_bow_proj, range_proj_partial, "erasing polygon"),
    class = "shiny.silent.error",
    regexp = "geometry of the erasing polygon is invalid"
  )

  range_bad_360 <- pretty_range_poly_func(c(0, 360, -90, 90), st_crs(4326))
  expect_error(
    pretty_int_func(sf_valid_ll, range_bad_360, "selected predictions"),
    class = "shiny.silent.error",
    regexp = "specified map range does not form a valid polygon"
  )

  err_360 <- try(stop("antimeridian conversion failed"), silent = TRUE)
  expect_error(
    pretty_validate_geom_error(
      sf_valid_ll, NULL, "selected predictions", err_360
    ),
    class = "shiny.silent.error",
    regexp = "Unable to process the geometry.*antimeridian conversion failed"
  )
})

test_that("addobj_gis_check_shiny handles multi-feature invalid projected polygons", {
  shiny_dir <- system.file("shiny", package = "eSDM")

  srv <- function(input, output, session) {
    crs.ll <- st_crs(4326)
    source(file.path(shiny_dir, "server_other", "server_funcs.R"), local = TRUE)
    source(
      file.path(shiny_dir, "server_5_prettyPlot", "server_5_prettyPlot_addobj.R"),
      local = TRUE
    )
  }

  bow1 <- st_polygon(list(rbind(c(0, 0), c(2, 2), c(2, 0), c(0, 2), c(0, 0))))
  bow2 <- st_polygon(list(rbind(
    c(10, 0), c(12, 2), c(12, 0), c(10, 2), c(10, 0)
  )))
  deg1 <- st_polygon(list(rbind(c(0, 0), c(1, 0), c(2, 0), c(0, 0))))
  deg2 <- st_polygon(list(rbind(c(10, 0), c(11, 0), c(12, 0), c(10, 0))))
  ok1 <- st_polygon(list(rbind(c(0, 0), c(2, 0), c(2, 2), c(0, 2), c(0, 0))))

  sf_bows_proj <- st_sf(id = 1:2, geometry = st_sfc(bow1, bow2, crs = 3857))
  sf_degs_proj <- st_sf(id = 1:2, geometry = st_sfc(deg1, deg2, crs = 3857))
  sf_ok_ll <- st_sf(id = 1, geometry = st_sfc(ok1, crs = 4326))
  sf_pts_ll <- st_sf(id = 1, geometry = st_sfc(st_point(c(0, 0)), crs = 4326))

  testServer(srv, {
    res_bows <- addobj_gis_check_shiny(sf_bows_proj, obj.type = 2)
    expect_s3_class(res_bows, "sfc_POLYGON")
    expect_equal(length(res_bows), 2)

    res_degs <- addobj_gis_check_shiny(sf_degs_proj, obj.type = 2)
    expect_s3_class(res_degs, "sfc_POLYGON")
    expect_equal(length(res_degs), 2)

    res_ok <- addobj_gis_check_shiny(sf_ok_ll, obj.type = 2)
    expect_s3_class(res_ok, "sfc_POLYGON")

    expect_error(
      addobj_gis_check_shiny(sf_pts_ll, obj.type = 2),
      class = "shiny.silent.error",
      regexp = "does not match the selected object type"
    )
  })
})

test_that("Save map on High Quality Maps emits informative error on invalid geometry", {
  shiny_dir <- system.file("shiny", package = "eSDM")

  srv <- function(input, output, session) {
    crs.ll <- st_crs(4326)
    pal.esdm <- rep("#000000", 10)
    leg.perc.esdm <- as.character(1:10)
    dataTableProxy <- function(...) NULL
    selectRows <- function(...) NULL

    source(file.path(shiny_dir, "server_other", "server_funcs_preview360.R"), local = TRUE)
    source(file.path(shiny_dir, "server_other", "server_reactiveValues.R"), local = TRUE)
    source(file.path(shiny_dir, "server_5_prettyPlot", "server_5_prettyPlot.R"), local = TRUE)
    source(file.path(shiny_dir, "server_5_prettyPlot", "server_5_prettyPlot_funcs.R"), local = TRUE)
    source(file.path(shiny_dir, "server_5_prettyPlot", "server_5_prettyPlot_prep.R"), local = TRUE)
    source(file.path(shiny_dir, "server_5_prettyPlot", "server_5_prettyPlot_toplot.R"), local = TRUE)
  }

  valid_poly <- st_polygon(list(rbind(
    c(0, 0), c(2, 0), c(2, 2), c(0, 2), c(0, 0)
  )))
  bow_poly <- st_polygon(list(rbind(
    c(0, 0), c(2, 2), c(2, 0), c(0, 2), c(0, 0)
  )))

  sf_valid <- st_sf(
    Pred = 1, SE = NA_real_, Weight = NA_real_, idx = 1L,
    geometry = st_sfc(valid_poly, crs = 4326), agr = "constant"
  )
  sf_bow <- st_sf(
    Pred = 1, SE = NA_real_, Weight = NA_real_, idx = 1L,
    geometry = st_sfc(bow_poly, crs = 4326), agr = "constant"
  )
  sf_bow_360 <- st_sf(
    Pred = 1:2, SE = NA_real_, Weight = NA_real_, idx = 1:2,
    geometry = st_sfc(
      bow_poly + c(178, 0),
      valid_poly + c(-180, 0),
      crs = 4326
    ),
    agr = "constant"
  )

  set_default_inputs <- function(session, addobj = FALSE,
                                 xmin = -1, xmax = 3, ymin = -1, ymax = 3) {
    session$setInputs(
      pretty_mapcontrol = 1,
      pretty_table_orig_out_rows_selected = 1,
      pretty_table_over_out_rows_selected = NULL,
      pretty_table_ens_out_rows_selected = NULL,
      pretty_proj_ll = TRUE,
      pretty_range_xmin = xmin,
      pretty_range_xmax = xmax,
      pretty_range_ymin = ymin,
      pretty_range_ymax = ymax,
      pretty_background_color = "white",
      pretty_na_color_check = FALSE,
      pretty_na_color = "gray",
      pretty_color_perc = 2,
      pretty_color_palette = 1,
      pretty_legend = FALSE,
      pretty_legend_size = 1.0,
      pretty_legend_round = 3,
      pretty_title = "Test",
      pretty_xlab = "Lon",
      pretty_ylab = "Lat",
      pretty_title_cex = 1.3,
      pretty_lab_cex = 1,
      pretty_margin_in1 = 0.02,
      pretty_margin_in2 = 0.02,
      pretty_margin_in3 = 0,
      pretty_margin_in4 = 0,
      pretty_margin_out = 0.02,
      pretty_tick = FALSE,
      pretty_tick_which = 2,
      pretty_tick_lon_start = 0,
      pretty_tick_lon_interval = 1,
      pretty_tick_lat_start = 0,
      pretty_tick_lat_interval = 1,
      pretty_tick_lw = 1,
      pretty_tick_alpha = 1,
      pretty_tick_color = "black",
      pretty_tick_label_inout = 2,
      pretty_tick_label_size = 1,
      pretty_addobj = addobj,
      pretty_toplot_add_id = "Original 1 ID"
    )
  }

  testServer(srv, {
    val.pretty.color.num(10)
    vals$models.ll <- list(sf_bow)
    vals$models.orig <- list(sf_bow)
    vals$models.names <- "bow.shp"
    vals$models.data.names <- list(c("Pred", NA_character_, NA_character_))
    vals$models.pred.type <- 1
    vals$models.specs <- list(c("1 deg", "1", "1", "1", "0, 2, 0, 2"))

    set_default_inputs(session)
    session$setInputs(pretty_toplot_add_execute = 1)
    expect_error(
      pretty_toplot_add(),
      class = "shiny.silent.error",
      regexp = "geometry of the selected predictions is invalid"
    )

    vals$models.ll <- list(sf_valid)
    vals$models.orig <- list(sf_valid)
    vals$pretty.addobj <- list(list(
      obj = st_sfc(bow_poly, crs = 4326),
      obj.text = "Erasing polygon",
      obj.own = 1,
      obj.which = 2,
      obj.type = 2,
      obj.order = 2,
      col.ptfill = "tan",
      col.absborder = "black",
      pchlty = 1,
      cexlwd = 0.3
    ))
    set_default_inputs(session, addobj = TRUE)
    session$setInputs(pretty_toplot_add_execute = 2)
    expect_error(
      pretty_toplot_add(),
      class = "shiny.silent.error",
      regexp = "geometry of the erasing polygon is invalid"
    )

    set_default_inputs(session, addobj = FALSE, xmin = 3, xmax = 1)
    session$setInputs(pretty_toplot_add_execute = 3)
    expect_error(
      pretty_toplot_add(),
      class = "shiny.silent.error",
      regexp = "Longitude minimum.*must be less than"
    )

    vals$models.ll <- list(sf_bow_360)
    vals$models.orig <- list(sf_bow_360)
    set_default_inputs(session, addobj = FALSE, xmin = 175, xmax = 185)
    session$setInputs(pretty_toplot_add_execute = 4)
    expect_error(
      pretty_toplot_add(),
      class = "shiny.silent.error",
      regexp = "geometry of the selected predictions is invalid"
    )

    vals$models.ll <- list(sf_valid)
    vals$models.orig <- list(sf_valid)
    set_default_inputs(session, addobj = FALSE)
    session$setInputs(pretty_toplot_add_execute = 5)
    expect_equal(pretty_toplot_add(), "Saved map 'Original 1 ID'")
  })
})
