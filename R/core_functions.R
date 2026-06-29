# ===========================================================================
# pHOptode - Core Functions
# Planar optode pH image processing functions
# Author: Xi Sun, Yunnan Academy of Agricultural Sciences (sunxi_36@163.com)
# ===========================================================================

#' @title pHOptode: Planar Optode pH Image Analysis Toolkit
#'
#' @description
#' A comprehensive toolkit for processing planar optode fluorescence images
#' for high-resolution 2D pH mapping. Provides interactive point-clicking,
#' sigmoid calibration fitting, raster computation, rotation/cropping,
#' point-value and line-transect extraction.
#'
#' @docType package
#' @name pHOptode
NULL

# ---- Channel Ratio Computation ----

#' Compute indicator/reference channel ratio from multi-band image
#'
#' @param img A RasterStack or RasterBrick (e.g., from raster::stack)
#' @param indicator_band Integer, band index for indicator fluorescence
#' @param reference_band Integer, band index for reference fluorescence
#' @return A RasterLayer of the ratio (indicator / reference)
#' @export
#' @examples
#' \dontrun{
#' img <- raster::stack("fluorescence_image.jpg")
#' ratio <- compute_ratio(img, indicator_band = 2, reference_band = 1)
#' }
compute_ratio <- function(img, indicator_band, reference_band) {
  bind_ch  <- img[[indicator_band]]
  ref_ch   <- img[[reference_band]]
  ratio    <- bind_ch / ref_ch
  return(ratio)
}

# ---- Interactive Point Picking ----

#' Pick points interactively on a raster plot
#'
#' Click on a plot to record pixel coordinates. Click outside the plot area
#' (left/top) or press ESC to finish.
#'
#' @param rast A RasterLayer to display
#' @param buffer Numeric, buffer radius in pixel units for value extraction
#' @param col Color palette for plotting
#' @return data.frame with columns x, y, id
#' @export
pick_points <- function(rast, buffer = 5, col = NULL) {
  if (is.null(col)) col <- rev(rainbow(40, start = 0, end = 4/6))

  # Store original par to restore later
  op <- par(no.readonly = TRUE)
  on.exit(par(op))

  plot(rast, col = col)

  points_data <- data.frame(x = numeric(), y = numeric(), id = character())
  i <- 0
  cat("Click on plot to pick points. Click outside plot area to stop.\n")

  while (TRUE) {
    coords <- tryCatch(locator(1), error = function(e) NULL)
    if (is.null(coords)) break

    i <- i + 1
    points_data <- rbind(points_data, data.frame(
      x  = coords$x,
      y  = coords$y,
      id = as.character(i),
      stringsAsFactors = FALSE
    ))

    # Mark point on plot
    if (i >= 1) {
      pt_sf <- st_multipoint(as.matrix(points_data[i, 1:2]))
      buf   <- st_buffer(pt_sf, buffer)
      plot(buf, add = TRUE, col = grDevices::adjustcolor("red", 0.3),
           border = "red")
      text(coords$x, coords$y, labels = i, pos = 3, offset = 0.5, cex = 0.8)
    }
  }

  cat(sprintf("Picked %d points.\n", i))
  return(points_data)
}

# ---- Extract Raster Values at Points ----

#' Extract raster values around clicked points
#'
#' @param rast A RasterLayer
#' @param click_coords data.frame with x, y columns (from pick_points)
#' @param buffer Numeric, buffer radius in pixel units
#' @return Numeric vector of mean values within each buffer
#' @export
extract_points_values <- function(rast, click_coords, buffer = 5) {
  coords_mat <- cbind(click_coords$x, click_coords$y)

  # Extract with buffer (method='simple' for speed)
  vals_list <- raster::extract(rast, coords_mat,
                               method = 'simple', buffer = buffer)

  # Mean of values within each buffer
  vals_mean <- simplify2array(lapply(vals_list, mean, na.rm = TRUE))
  return(vals_mean)
}

# ---- pH Prediction from Sigmoid Parameters ----

#' Predict pH from ratio using Boltzmann sigmoid calibration
#'
#' @param ratio_rast A RasterLayer of indicator/reference ratio values
#' @param nls_fit An nls object from fit_sigmoid_single
#' @return A RasterLayer of predicted pH values
#' @export
pH.predict <- function(ratio_rast, nls_fit) {
  cf  <- summary(nls_fit)$coefficients
  m1  <- cf["m1", "Estimate"]
  m2  <- cf["m2", "Estimate"]
  b   <- cf["b",  "Estimate"]
  pKa <- cf["pKa","Estimate"]

  # Correct inverse sigmoid: pH = pKa + b * log((m1-R)/(R-m2))
  # Derived from: R = m2 + (m1-m2)/(1 + exp((pH-pKa)/b))
  # => exp((pH-pKa)/b) = (m1-R)/(R-m2)
  # => pH = pKa + b * log((m1-R)/(R-m2))
  pH_rast <- pKa + b * log((m1 - ratio_rast) / (ratio_rast - m2))
  names(pH_rast) <- "pH"
  return(pH_rast)
}

# ---- pH Prediction from Explicit Parameters ----

#' Compute pH raster from ratio using explicit sigmoid parameters
#'
#' @param ratio_rast A RasterLayer of ratio values
#' @param m1 Numeric, upper asymptote
#' @param m2 Numeric, lower asymptote
#' @param b Numeric, slope factor
#' @param pKa Numeric, inflection point
#' @return A RasterLayer of predicted pH
#' @export
compute_pH_raster <- function(ratio_rast, m1, m2, b, pKa) {
  pH_rast <- pKa + b * log((m1 - ratio_rast) / (ratio_rast - m2))
  names(pH_rast) <- "pH"
  return(pH_rast)
}

# ---- Rotation ----

#' Rotate raster 90 degrees counter-clockwise
#'
#' Equivalent to transpose then vertical flip.
#'
#' @param rast A RasterLayer
#' @return A RasterLayer rotated 90 degrees CCW
#' @export
rotate90 <- function(rast) {
  rotated <- t(rast) |> raster::flip("y")
  return(rotated)
}

#' Rotate raster by arbitrary angle (multiples of 90 degrees)
#'
#' @param rast A RasterLayer
#' @param angle Numeric, rotation angle in degrees (0, 90, 180, 270)
#' @return A RasterLayer rotated by angle
#' @export
rotate_raster <- function(rast, angle = 0) {
  angle <- angle %% 360
  if (angle == 0 || angle == 360) {
    return(rast)
  } else if (angle == 90) {
    return(t(rast) |> raster::flip("y"))
  } else if (angle == 180) {
    return(raster::flip(rast, "x") |> raster::flip("y"))
  } else if (angle == 270) {
    return(raster::flip(rast, "x") |> t())
  } else {
    warning("Only multiples of 90 degrees supported for raster rotation; returning original.")
    return(rast)
  }
}

# ---- Interactive Crop ----

#' Crop raster by clicking two corners on a plot
#'
#' Click two points (top-left and bottom-right) to define crop extent.
#'
#' @param rast A RasterLayer
#' @return A cropped RasterLayer
#' @export
crop_by_click <- function(rast) {
  op <- par(no.readonly = TRUE)
  on.exit(par(op))

  plot(rast)
  cat("Click top-left corner, then bottom-right corner...\n")
  coords <- locator(2)

  if (length(coords$x) < 2) {
    warning("Not enough points clicked; returning original raster.")
    return(rast)
  }

  ext <- raster::extent(
    min(coords$x), max(coords$x),
    min(coords$y), max(coords$y)
  )
  cropped <- raster::crop(rast, ext)
  cat("Raster cropped.\n")
  return(cropped)
}

#' Crop raster by explicitly specified extent (xmin, xmax, ymin, ymax)
#'
#' @param rast A RasterLayer
#' @param xmin Numeric
#' @param xmax Numeric
#' @param ymin Numeric
#' @param ymax Numeric
#' @return A cropped RasterLayer
#' @export
crop_raster <- function(rast, xmin, xmax, ymin, ymax) {
  ext <- raster::extent(xmin, xmax, ymin, ymax)
  return(raster::crop(rast, ext))
}

# ---- Interactive Line Drawing ----

#' Pick points to define a polyline on a plot
#'
#' Click to add vertices; click outside plot to stop.
#'
#' @return An sf LINESTRING object
#' @export
pick_line <- function() {
  points_data <- data.frame(x = numeric(), y = numeric(),
                            stringsAsFactors = FALSE)
  i <- 0
  cat("Click to add vertices for polyline. Click outside plot to stop.\n")

  while (TRUE) {
    coords <- tryCatch(locator(1), error = function(e) NULL)
    if (is.null(coords)) break

    i <- i + 1
    points_data <- rbind(points_data, data.frame(
      x = coords$x, y = coords$y, stringsAsFactors = FALSE
    ))

    if (i >= 2) {
      seg <- st_linestring(as.matrix(points_data[(i-1):i, 1:2]))
      plot(seg, add = TRUE, col = "red", lwd = 2)
    }
  }

  if (nrow(points_data) < 2) {
    stop("At least 2 points needed to define a line.")
  }

  line <- st_linestring(as.matrix(points_data[, 1:2])) |> st_sfc()
  cat(sprintf("Line drawn with %d vertices.\n", i))
  return(line)
}

# ---- Extract Values Along Line ----

#' Extract raster values at intervals along a polyline
#'
#' @param rast A RasterLayer
#' @param line An sf LINESTRING object
#' @param interval Numeric, sampling interval in real-world units (e.g. mm)
#' @param length Numeric, total transect length in real-world units (e.g. mm)
#' @param res Numeric, resolution conversion factor (mm per pixel)
#' @return data.frame with columns: distance_mm, value
#' @export
pick_values_along_line <- function(rast, line, interval = 0.1,
                                   length = 30, res = 120/4296) {
  # Get vertex coordinates of the polyline
  coords <- sf::st_coordinates(line)
  if (nrow(coords) < 2) stop("Line must have at least 2 vertices")

  # Compute cumulative pixel distance along polyline
  n_verts <- nrow(coords)
  cum_dist_px <- numeric(n_verts)
  for (i in 2:n_verts) {
    dx <- coords[i, 1] - coords[i - 1, 1]
    dy <- coords[i, 2] - coords[i - 1, 2]
    cum_dist_px[i] <- cum_dist_px[i - 1] + sqrt(dx^2 + dy^2)
  }

  # Total actual line length in mm
  actual_total_mm <- cum_dist_px[n_verts] * res

  # Clamp requested length to actual line length
  use_length_mm <- min(length, actual_total_mm)

  # Generate sample distances in mm: 0, interval, 2*interval, ... <= use_length_mm
  sample_dists_mm <- seq(0, use_length_mm, by = interval)

  # For each sample distance, interpolate (x, y) along polyline
  interp_xy <- function(d_mm) {
    d_px <- d_mm / res
    # Find segment that contains d_px
    seg_idx <- which(cum_dist_px >= d_px)[1]
    if (is.na(seg_idx)) seg_idx <- n_verts   # clamp to end
    if (seg_idx < 2)    seg_idx <- 2
    seg_len_px <- cum_dist_px[seg_idx] - cum_dist_px[seg_idx - 1]
    t <- if (seg_len_px > 1e-12) {
      (d_px - cum_dist_px[seg_idx - 1]) / seg_len_px
    } else 0.5
    t <- max(0, min(1, t))
    x <- coords[seg_idx - 1, 1] + t * (coords[seg_idx, 1] - coords[seg_idx - 1, 1])
    y <- coords[seg_idx - 1, 2] + t * (coords[seg_idx, 2] - coords[seg_idx - 1, 2])
    c(x, y)
  }

  pts_mat <- t(sapply(sample_dists_mm, interp_xy))  # n x 2 matrix

  # --- Out-of-bounds safety: mark coordinates outside raster extent ---
  ext <- raster::extent(rast)
  in_bounds <- (pts_mat[, 1] >= ext@xmin & pts_mat[, 1] <= ext@xmax &
                pts_mat[, 2] >= ext@ymin & pts_mat[, 2] <= ext@ymax)

  # Extract raster values only for in-bounds points
  vals_mean <- rep(NA_real_, nrow(pts_mat))
  if (any(in_bounds)) {
    pts_in <- pts_mat[in_bounds, , drop = FALSE]
    vals   <- raster::extract(rast, pts_in, buffer = 0.5 / res)
    if (is.list(vals)) {
      vals_mean[in_bounds] <- sapply(vals, function(x) if (length(x) > 0) mean(x, na.rm = TRUE) else NA)
    } else {
      vals_mean[in_bounds] <- as.numeric(vals)
    }
  }

  # Build output
  result <- data.frame(
    distance_mm = sample_dists_mm,
    value       = vals_mean,
    stringsAsFactors = FALSE
  )
  return(result)
}

#' Extract line profile from pH raster (user-friendly wrapper)
#'
#' @param rast A RasterLayer of pH values
#' @param vertices data.frame with x, y pixel coordinates defining the polyline
#' @param interval Numeric, sampling interval in mm (default 0.1)
#' @param total_length Numeric, total transect length in mm (default 30)
#' @param res Numeric, resolution in mm/pixel (default based on 120mm / 4296px)
#' @return data.frame with columns distance_mm and pH_value
#' @export
extract_line_profile <- function(rast, vertices, interval = 0.1,
                                 total_length = 30, res = 120/4296) {
  line <- st_linestring(as.matrix(vertices)) |> st_sfc()
  result <- pick_values_along_line(rast, line, interval, total_length, res)
  colnames(result)[2] <- "pH_value"
  return(result)
}

# ---- Perpendicular Line ----

#' Create a perpendicular line at a given point along a polyline
#'
#' @param line An sf LINESTRING object
#' @param position Numeric, distance from start in mm
#' @param half_width Numeric, half-width of perpendicular in mm (default 10)
#' @param res Numeric, resolution conversion factor (mm per pixel)
#' @return An sf LINESTRING perpendicular to the main line
#' @export
p_line <- function(line, position = 5, half_width = 10, res = 120/4296) {
  # Get tangent direction near the specified position
  delta <- 0.2 / res  # small offset for tangent calculation
  d1 <- max(0, position / res - delta)
  d2 <- position / res
  d3 <- position / res + delta

  sample_pts <- c(d1, d2, d3)
  pts_along <- sf::st_line_sample(line, sample = sample_pts,
                                  type = "regular")

  coords <- sf::st_coordinates(pts_along)
  if (nrow(coords) < 3) {
    # Fallback: use start and end
    coords_all <- sf::st_coordinates(line)
    mid_idx <- nrow(coords_all) %/% 2
    dx <- coords_all[nrow(coords_all), 1] - coords_all[1, 1]
    dy <- coords_all[nrow(coords_all), 2] - coords_all[1, 2]
    angle <- atan2(dy, dx)
  } else {
    dx <- coords[3, 1] - coords[1, 1]
    dy <- coords[3, 2] - coords[1, 2]
    angle <- atan2(dy, dx)
  }

  # Perpendicular direction
  angle_perp <- angle - pi / 2
  hw_px <- half_width / res

  center <- if (nrow(coords) >= 2) {
    if (nrow(coords) >= 3) coords[2, 1:2] else coords[1, 1:2]
  } else {
    sf::st_coordinates(line)[1, 1:2]
  }

  pt_a <- c(center[1] + hw_px * cos(angle_perp),
            center[2] + hw_px * sin(angle_perp))
  pt_b <- c(center[1] - hw_px * cos(angle_perp),
            center[2] - hw_px * sin(angle_perp))

  p_line_sf <- st_linestring(rbind(pt_a, pt_b)) |> st_sfc()
  return(p_line_sf)
}

# ---- Perpendicular Cross-Section Extraction ----

#' Extract pH values along perpendicular lines crossing a transect
#'
#' At regular intervals along the main polyline, perpendicular segments
#' are created. pH values are extracted at sampling points along each
#' perpendicular.
#'
#' @param rast A RasterLayer (pH map)
#' @param verts data.frame with columns x, y (polyline vertices in pixel coordinates)
#' @param spacing_mm Distance between perpendicular lines in mm
#' @param perp_length_mm Total length of each perpendicular segment in mm
#' @param interval_mm Sampling interval along perpendicular in mm
#' @param res Resolution (mm per pixel)
#' @return data.frame with columns pos_along (mm along transect),
#'         perp_dist (mm from transect center), and pH
#' @export
pick_values_perpendicular <- function(rast, verts, spacing_mm = 5,
                                      perp_length_mm = 10, interval_mm = 0.1,
                                      res = 120 / 4296) {
  nv <- nrow(verts)
  if (nv < 2) return(NULL)

  # Cumulative pixel distance along polyline
  cum_dist_px <- numeric(nv)
  for (i in 2:nv) {
    seg_dx <- verts$x[i] - verts$x[i - 1]
    seg_dy <- verts$y[i] - verts$y[i - 1]
    cum_dist_px[i] <- cum_dist_px[i - 1] + sqrt(seg_dx^2 + seg_dy^2)
  }
  total_mm <- cum_dist_px[nv] * res

  if (total_mm < spacing_mm) {
    # Line too short for spacing; place one perpendicular at center
    positions_mm <- total_mm / 2
  } else {
    positions_mm <- seq(spacing_mm, total_mm - spacing_mm, by = spacing_mm)
    if (length(positions_mm) == 0) positions_mm <- total_mm / 2
  }

  half_len_px <- (perp_length_mm / 2) / res
  sample_step_px <- interval_mm / res
  n_side <- max(1, floor(half_len_px / sample_step_px))
  sample_dists_px <- seq(-n_side, n_side) * sample_step_px

  all_points <- list()

  for (pos_mm in positions_mm) {
    pos_px <- pos_mm / res

    # Find segment containing this position
    seg_idx <- which(cum_dist_px >= pos_px)[1]
    if (is.na(seg_idx)) seg_idx <- nv
    if (seg_idx < 2) seg_idx <- 2

    # Interpolate center point (x, y)
    seg_start <- cum_dist_px[seg_idx - 1]
    seg_end   <- cum_dist_px[seg_idx]
    seg_len   <- seg_end - seg_start
    t <- if (seg_len > 1e-9) (pos_px - seg_start) / seg_len else 0.5
    t <- max(0, min(1, t))
    cx <- verts$x[seg_idx - 1] + t * (verts$x[seg_idx] - verts$x[seg_idx - 1])
    cy <- verts$y[seg_idx - 1] + t * (verts$y[seg_idx] - verts$y[seg_idx - 1])

    # Tangent (segment direction)
    dx <- verts$x[seg_idx] - verts$x[seg_idx - 1]
    dy <- verts$y[seg_idx] - verts$y[seg_idx - 1]
    dir_len <- sqrt(dx^2 + dy^2)
    if (dir_len < 1e-9) next

    # Unit perpendicular vector (rotated -90 deg)
    perp_x <- -dy / dir_len
    perp_y <-  dx / dir_len

    for (k in seq_along(sample_dists_px)) {
      d_px <- sample_dists_px[k]
      px <- cx + perp_x * d_px
      py <- cy + perp_y * d_px
      all_points[[length(all_points) + 1]] <- data.frame(
        pos_along = pos_mm,
        perp_dist = d_px * res,
        x = px, y = py,
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(all_points) == 0) return(NULL)

  pts_df <- do.call(rbind, all_points)

  # --- Out-of-bounds safety: mark coordinates outside raster extent ---
  ext <- raster::extent(rast)
  pts_matrix <- as.matrix(pts_df[, c("x", "y")])
  in_bounds <- (pts_matrix[, 1] >= ext@xmin & pts_matrix[, 1] <= ext@xmax &
                pts_matrix[, 2] >= ext@ymin & pts_matrix[, 2] <= ext@ymax)

  vals_mean <- rep(NA_real_, nrow(pts_matrix))
  if (any(in_bounds)) {
    pts_in <- pts_matrix[in_bounds, , drop = FALSE]
    vals   <- raster::extract(rast, pts_in, buffer = 0.5 / res)
    vals_mean[in_bounds] <- sapply(vals, function(x) if (length(x) > 0) mean(x, na.rm = TRUE) else NA)
  }

  pts_df$pH <- rev(vals_mean)
  pts_df$x <- NULL
  pts_df$y <- NULL

  return(pts_df)
}

# ---- Sigmoid Calibration Fitting ----

#' Fit single-site Boltzmann sigmoid calibration
#'
#' y = m2 + (m1 - m2) / (1 + exp((x - pKa) / b))
#'
#' @param x Numeric vector of known pH values
#' @param y Numeric vector of observed ratio values
#' @param start Optional list of starting parameters (m1, m2, b, pKa)
#' @return An nls model object
#' @export
fit_sigmoid_single <- function(x, y, start = NULL) {
  if (is.null(start)) {
    start <- list(
      m1  = max(y, na.rm = TRUE) * 1.1,
      m2  = min(y, na.rm = TRUE) * 0.9,
      b   = -0.3,
      pKa = stats::median(x, na.rm = TRUE)
    )
  }

  data_df <- data.frame(x = x, y = y)

  fit <- nls(y ~ m2 + (m1 - m2) / (1 + exp((x - pKa) / b)),
             data = data_df,
             start = start)

  return(fit)
}

#' Fit double-site Boltzmann sigmoid calibration
#'
#' y = m2 + A1/(1+exp((x-pKa1)/b1)) + A2/(1+exp((x-pKa2)/b2))
#'
#' @param x Numeric vector of known pH values
#' @param y Numeric vector of observed ratio values
#' @param start Optional list of starting parameters
#' @return An nls model object
#' @export
fit_sigmoid_double <- function(x, y, start = NULL) {
  if (is.null(start)) {
    start <- list(
      m2   = min(y, na.rm = TRUE) * 0.9,
      A1   = (max(y, na.rm = TRUE) - min(y, na.rm = TRUE)) * 0.6,
      b1   = -0.3,
      pKa1 = stats::quantile(x, 0.25, na.rm = TRUE),
      A2   = (max(y, na.rm = TRUE) - min(y, na.rm = TRUE)) * 0.4,
      b2   = -0.3,
      pKa2 = stats::quantile(x, 0.75, na.rm = TRUE)
    )
  }

  data_df <- data.frame(x = x, y = y)

  fit <- nls(y ~ m2 + A1/(1 + exp((x - pKa1)/b1)) + A2/(1 + exp((x - pKa2)/b2)),
             data = data_df,
             start = start)

  return(fit)
}

#' Compute R-squared and adjusted R-squared for nls fit
#'
#' @param nls_fit An nls model object
#' @return A named numeric vector with R_squared and R_squared_adj
#' @export
calc_r_squared <- function(nls_fit) {
  y_obs   <- nls_fit$m$lhs()
  y_pred  <- predict(nls_fit)
  TSS     <- sum((y_obs - mean(y_obs))^2)
  RSS     <- sum(resid(nls_fit)^2)
  R2      <- 1 - RSS / TSS
  n       <- length(y_obs)
  p       <- length(coef(nls_fit))
  R2_adj  <- 1 - (1 - R2) * (n - 1) / (n - p - 1)
  return(c(R_squared = R2, R_squared_adj = R2_adj))
}

#' Get calibration parameter summary from nls fit
#'
#' @param nls_fit An nls model object (single or double sigmoid)
#' @return A data.frame of parameter names, estimates, std errors, t-values, p-values
#' @export
get_calibration_params <- function(nls_fit) {
  s <- summary(nls_fit)
  df <- as.data.frame(s$coefficients)
  df$parameter <- rownames(df)
  rownames(df) <- NULL
  df <- df[, c("parameter", "Estimate", "Std. Error", "t value", "Pr(>|t|)")]
  colnames(df) <- c("parameter", "estimate", "std_error", "t_value", "p_value")
  return(df)
}

# ---- Dynamic Range Calculation ----

#' Calculate dynamic range for single sigmoid
#'
#' For a Boltzmann sigmoid y = m2 + (m1-m2)/(1+exp((x-pKa)/b)),
#' the normalized response is (y-m2)/(m1-m2).
#' At fraction p: (y-m2)/(m1-m2) = p => exp((x-pKa)/b) = (1-p)/p
#' => x = pKa + b * log((1-p)/p)
#'
#' @param nls_fit Single sigmoid nls fit
#' @param range_type Character: "10_90" for 10%~90%, "20_80" for 20%~80%
#' @return data.frame with pH_low, pH_high, delta_pH, pKa, b, and range_label
#' @export
calc_dynamic_range <- function(nls_fit, range_type = "10_90") {
  cf   <- coef(nls_fit)
  pKa  <- cf["pKa"]
  b    <- cf["b"]

  if (range_type == "20_80") {
    p_low  <- 0.20
    p_high <- 0.80
    label  <- "20%~80%"
  } else {
    p_low  <- 0.10
    p_high <- 0.90
    label  <- "10%~90%"
  }

  # pH at normalized fraction p: pH = pKa + b * log((1-p)/p)
  pH_low  <- pKa + b * log((1 - p_low)  / p_low)
  pH_high <- pKa + b * log((1 - p_high) / p_high)

  # Ensure low < high
  pH_lo <- min(pH_low, pH_high)
  pH_hi <- max(pH_low, pH_high)

  data.frame(
    pH_low    = pH_lo,
    pH_high   = pH_hi,
    delta_pH  = pH_hi - pH_lo,
    pKa       = pKa,
    b         = b,
    range_label = label,
    stringsAsFactors = FALSE
  )
}
