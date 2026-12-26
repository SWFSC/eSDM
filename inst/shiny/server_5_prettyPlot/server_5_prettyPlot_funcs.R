# Functions used in pretty plot section

###############################################################################
# Create a sfc object from vector of plot limits (e.g. output of st_bbox())
#   x format: c(xmin, xmax, ymin, ymax)
pretty_range_poly_func <- function(x, poly.crs) {
  stopifnot(length(x) == 4)

  poly.x <- x[c(1, 1, 2, 2, 1)]
  poly.y <- x[c(3, 4, 4, 3, 3)]

  st_sfc(
    st_polygon(list(cbind(poly.x, poly.y))), crs = poly.crs
  )
}


###############################################################################
# Check if x is completely within y, and if not then clip x by y
# tmap explanation
#   tmap can plot objects in [0, 360] range, but only if object has some
#     area in [0, 180] and 'bbox' arg of tm_shape() is specified
#   tmap can plot objects in (180, 360] range only when crs is NA,
#     although this does warnings to be printed. One warning can be taken care
#     of using 'projection' arg of tm_shape()
pretty_int_func <- function(x, y, x.name) {
  UseMethod("pretty_int_func")
}

pretty_int_func.sf <- function(x, y, x.name) {
  pretty_int_clip(x, y, x.name, nrow(x))
}

pretty_int_func.sfc <- function(x, y, x.name) {
  pretty_int_clip(x, y, x.name, length(x))
}


#------------------------------------------------------------------------------
# Shared intersection and validation helper for sf and sfc objects
pretty_int_clip <- function(x, y, x.name, n.orig) {
  x.orig <- x

  cover <- try(suppressMessages(st_covers(y, x)), silent = TRUE)
  if (inherits(cover, "try-error")) {
    pretty_validate_geom_error(x.orig, y, x.name, cover)
  }

  if (length(cover[[1]]) != n.orig) {
    x <- try(suppressMessages(st_intersection(x, y)), silent = TRUE)
    if (inherits(x, "try-error")) {
      pretty_validate_geom_error(x.orig, y, x.name, x)
    }
  }

  if (identical(x.name, "selected predictions")) {
    val.message <- paste(
      "Error: None of the geometry of the", x.name,
      "is within the specified map range;",
      "adjust the map range to plot these predictions"
    )
  } else {
    val.message <- paste(
      "Error: None of the geometry of the", x.name,
      "is within the specified map range;",
      "either remove this object or adjust the map range"
    )
  }

  n.out <- if (inherits(x, "sf")) nrow(x) else length(x)
  geom.out <- if (inherits(x, "sf")) st_geometry(x) else x

  validate(
    need(n.out > 0 && !inherits(geom.out, "sfc_LINESTRING"), val.message)
  )

  x
}


#------------------------------------------------------------------------------
# Emit an informative Shiny validation error when spatial clipping fails
pretty_validate_geom_error <- function(x, y, x.name, err) {
  if (identical(x.name, "selected predictions")) {
    action.txt <- paste(
      "please ensure the predictions have valid geometry",
      "or try a different map coordinate system or map range"
    )
  } else {
    action.txt <- paste(
      "either remove this object, ensure it has valid geometry,",
      "or try a different map coordinate system or map range"
    )
  }

  x.valid <- try(st_is_valid(x), silent = TRUE)
  if (inherits(x.valid, "try-error") || !isTRUE(all(x.valid))) {
    reason.txt <- ""
    if (!inherits(x.valid, "try-error")) {
      bad.idx <- which(is.na(x.valid) | !x.valid)
      x.reason <- try(
        st_is_valid(st_geometry(x)[bad.idx], reason = TRUE), silent = TRUE
      )
      if (!inherits(x.reason, "try-error")) {
        reasons <- unique(
          x.reason[!is.na(x.reason) & x.reason != "Valid Geometry"]
        )
        if (length(reasons) > 0) {
          reason.txt <- paste0(" (", paste(reasons, collapse = "; "), ")")
        }
      }
    }

    validate(need(
      FALSE,
      paste0(
        "Error: The geometry of the ", x.name,
        " is invalid in the specified map coordinate system",
        reason.txt, "; ", action.txt
      )
    ))
  }

  if (!is.null(y)) {
    y.valid <- try(st_is_valid(y), silent = TRUE)
    if (inherits(y.valid, "try-error") || !isTRUE(all(y.valid))) {
      validate(need(
        FALSE,
        paste(
          "Error: The specified map range does not form a valid polygon",
          "in the specified map coordinate system;",
          "please adjust the map range values"
        )
      ))
    }
  }

  err.msg <- if (inherits(attr(err, "condition"), "condition")) {
    conditionMessage(attr(err, "condition"))
  } else {
    as.character(err)
  }

  validate(need(
    FALSE,
    paste0(
      "Error: Unable to process the geometry of the ", x.name,
      " within the specified map range (", err.msg, "); ", action.txt
    )
  ))
}


###############################################################################
# Set crs of objects as NA if their long range is (180, 360] dec deg
pretty_crsNA_func <- function(x) {
  y1 <- st_sfc(st_polygon(list(
    matrix(c(-180, 0, 0, -180, -180, -90, -90, 90, 90, -90), ncol = 2)
  )), crs = 4326)
  y1 <- st_transform(y1, st_crs(x))
  lon.180 <- abs(unname(st_bbox(y1))[1])

  if (st_bbox(x)[1] > lon.180) st_set_crs(x, NA) else x
}


###############################################################################
# Calculate color scheme data breaks and legend labels
pretty_colorscheme_func <- function(x, data.name, map.range, perc, color.num,
                                    leg.perc.esdm, leg.round) {
  # Clip predictions to map range
  y <- pretty_range_poly_func(map.range, st_crs(x))
  x <- pretty_int_func(x, y, "selected predictions")
  x.df <- st_set_geometry(x, NULL)[, data.name]

  # Get color scheme info for clipped predictions
  if (perc) {
    # Percentages
    data.breaks <- breaks_calc(x.df)
    labels.lab.pretty <- leg.perc.esdm

  } else {
    # Values
    data.breaks <- seq(
      min(x.df, na.rm = TRUE), max(x.df, na.rm = TRUE),
      length.out = (color.num + 1)
    )
    data.breaks.labs <- round(data.breaks, leg.round)
    labels.lab.pretty <- paste(
      format(head(data.breaks.labs, -1), nsmall = leg.round),
      format(tail(data.breaks.labs, -1), nsmall = leg.round),
      sep = " - "
    )
  }

  list(data.breaks, labels.lab.pretty)
}

###############################################################################
