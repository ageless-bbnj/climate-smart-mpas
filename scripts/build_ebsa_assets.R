#!/usr/bin/env Rscript
suppressPackageStartupMessages({
  library(png)
  library(jsonlite)
  library(readxl)
  library(parallel)
})

MERC_MAX_LAT <- 85.05112878
merc_y <- function(lat) {
  lat_c <- pmax(-MERC_MAX_LAT, pmin(MERC_MAX_LAT, lat))
  log(tan(pi / 4 + (lat_c * pi / 180) / 2))
}

extract_coords <- function(geom) {
  coords <- list()
  rec <- function(x) {
    if (is.list(x) && length(x) >= 2 && is.numeric(x[[1]]) && is.numeric(x[[2]])) {
      coords[[length(coords) + 1]] <<- c(x[[1]], x[[2]])
    } else if (is.list(x)) {
      for (el in x) rec(el)
    }
  }
  rec(geom$coordinates)
  do.call(rbind, coords)
}

# Normalize polygon coordinates to [-180, 180] for GeoJSON
normalize_coords_rec <- function(x) {
  if (is.list(x) && length(x) >= 2 && is.numeric(x[[1]]) && is.numeric(x[[2]])) {
    lon <- x[[1]]
    if (lon > 180) lon <- lon - 360
    if (lon < -180) lon <- lon + 360
    return(list(lon, x[[2]]))
  } else if (is.list(x)) {
    return(lapply(x, normalize_coords_rec))
  }
  x
}

get_plot_frame <- function(png_path) {
  img <- readPNG(png_path)
  blk <- (img[, , 1] < 0.05) & (img[, , 2] < 0.05) & (img[, , 3] < 0.05)
  rs <- rowSums(blk[, 1:1550])
  cs <- colSums(blk[, 1:1550])
  y_lines <- which(rs > 400)
  x_lines <- which(cs > 150)
  list(
    y_top = min(y_lines) + 2L,
    y_bot = max(y_lines) - 2L,
    x_left = min(x_lines) + 2L,
    x_right = max(x_lines) - 2L
  )
}

compute_ebsa_bbox <- function(m_coords, frame, d_m = 2500000) {
  lon <- m_coords[, 1]
  lat <- m_coords[, 2]
  R <- 6371007
  delta <- d_m / R
  delta_deg <- delta * 180 / pi
  ymin <- max(-90, min(lat) - delta_deg)
  ymax <- min(90, max(lat) + delta_deg)

  w_px <- frame$x_right - frame$x_left
  h_px <- frame$y_bot - frame$y_top
  asp_px <- w_px / h_px

  dlon <- asin(pmin(1, sin(delta) / pmax(1e-6, cos(lat * pi / 180)))) * 180 / pi
  xmin <- min(lon - dlon)
  xmax <- max(lon + dlon)

  is_360 <- (max(lon) > 180)
  mid_lat <- (ymin + ymax) / 2
  asp_360 <- (360 * cos(mid_lat * pi / 180)) / (ymax - ymin)
  asp_buf <- ((xmax - xmin) * cos(mid_lat * pi / 180)) / (ymax - ymin)

  wrap_360 <- FALSE
  if (abs(asp_px - asp_360) < abs(asp_px - asp_buf) && asp_px > 2.4) {
    xmin <- 0
    xmax <- 360
    wrap_360 <- TRUE
  } else if (is_360) {
    if (xmin < 0 || xmax > 360 || (xmax - xmin) >= 359) {
      xmin <- 0
      xmax <- 360
      wrap_360 <- TRUE
    } else {
      # shift [0, 360] -> [-180, 180] if both > 180
      if (xmin >= 180) {
        xmin <- xmin - 360
        xmax <- xmax - 360
      } else if (xmax > 180) {
        # crosses 180 without spanning full 360 -> keep [0, 360] wrap? Actually check
        xmin <- xmin - 360
        xmax <- xmax - 360
      }
    }
  } else {
    xmin <- max(-180, xmin)
    xmax <- min(180, xmax)
  }

  list(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, wrap_360 = wrap_360)
}

process_overlay_png <- function(src_png, out_webp, frame, bb, max_w = 720L) {
  img <- readPNG(src_png)
  crop <- img[frame$y_top:frame$y_bot, frame$x_left:frame$x_right, , drop = FALSE]
  h <- dim(crop)[1]
  w <- dim(crop)[2]

  # If 0..360 global width, shift [180, 360] to left and [0, 180] to right -> [-180, 180]
  if (bb$wrap_360) {
    half <- as.integer(floor(w / 2))
    crop <- abind_cols <- crop[, c((half + 1):w, 1:half), , drop = FALSE]
  }

  alpha <- matrix(1.0, nrow = h, ncol = w)
  is_white <- (crop[, , 1] > 0.97) & (crop[, , 2] > 0.97) & (crop[, , 3] > 0.97)
  alpha[is_white] <- 0.0

  ymin_c <- max(-MERC_MAX_LAT, bb$ymin)
  ymax_c <- min(MERC_MAX_LAT, bb$ymax)
  my_min <- merc_y(ymin_c)
  my_max <- merc_y(ymax_c)

  out_w <- min(max_w, w)
  lon_span <- if (bb$wrap_360) 360 else (bb$xmax - bb$xmin)
  dlon_rad <- lon_span * pi / 180
  out_h <- max(20L, as.integer(round(out_w * (my_max - my_min) / dlon_rad)))

  ys_out <- seq(my_max, my_min, length.out = out_h)
  lats_out <- (2 * atan(exp(ys_out)) - pi / 2) * 180 / pi
  src_rows <- pmin(h, pmax(1L, as.integer(round(1 + (bb$ymax - lats_out) / (bb$ymax - bb$ymin) * (h - 1)))))
  src_cols <- pmin(w, pmax(1L, as.integer(round(seq(1, w, length.out = out_w)))))

  out <- array(0, dim = c(out_h, out_w, 4))
  for (ch in 1:3) {
    out[, , ch] <- crop[src_rows, src_cols, ch]
  }
  out[, , 4] <- alpha[src_rows, src_cols]

  tmp_png <- tempfile(fileext = ".png")
  writePNG(out, tmp_png)
  system2("cwebp", c("-q", "80", "-alpha_q", "90", tmp_png, "-o", out_webp, "-quiet"))
  unlink(tmp_png)
}

process_static_png <- function(src_png, out_webp, target_w = 750L) {
  system2("cwebp", c("-q", "82", "-resize", as.character(target_w), "0", src_png, "-o", out_webp, "-quiet"))
}

codes <- read.csv("_private_data/EBSAcodesABNJ.csv")$x
xlsx_df <- read_excel("_private_data/EBSAoutputData.xlsx", sheet = 1)

dir.create("docs/assets/ebsa_overlays", recursive = TRUE, showWarnings = FALSE)
dir.create("docs/assets/ebsa_static", recursive = TRUE, showWarnings = FALSE)
dir.create("docs/assets/data", recursive = TRUE, showWarnings = FALSE)
dir.create("assets/ebsa_overlays", recursive = TRUE, showWarnings = FALSE)
dir.create("assets/ebsa_static", recursive = TRUE, showWarnings = FALSE)
dir.create("assets/data", recursive = TRUE, showWarnings = FALSE)

cat("Processing", length(codes), "EBSAs using", detectCores(), "cores...\n")

results <- mclapply(codes, function(code) {
  ebsa_dir <- file.path("_private_data/EBSA_pics", code)
  gj_path <- file.path(ebsa_dir, paste0(code, ".geojson"))
  gj <- fromJSON(gj_path, simplifyVector = FALSE)
  feat <- gj$features[[1]]
  props <- feat$properties

  m_coords <- extract_coords(feat$geometry)
  modern_png <- file.path(ebsa_dir, paste0(code, "modernimage.png"))
  frame <- get_plot_frame(modern_png)
  bb <- compute_ebsa_bbox(m_coords, frame)

  # Normalized polygon center for map zoom
  norm_lon <- m_coords[, 1]
  norm_lon <- ifelse(norm_lon > 180, norm_lon - 360, norm_lon)
  # Handle antimeridian split for center calculation
  if (max(norm_lon) - min(norm_lon) > 180) {
    pos_lon <- ifelse(norm_lon < 0, norm_lon + 360, norm_lon)
    c_lon <- mean(pos_lon)
    if (c_lon > 180) c_lon <- c_lon - 360
  } else {
    c_lon <- mean(norm_lon)
  }
  c_lat <- mean(m_coords[, 2])

  # Leaflet bounds [[ymin_c, xmin_l], [ymax_c, xmax_l]]
  xmin_l <- if (bb$wrap_360) -180 else bb$xmin
  xmax_l <- if (bb$wrap_360) 180 else bb$xmax
  ymin_c <- max(-MERC_MAX_LAT, bb$ymin)
  ymax_c <- min(MERC_MAX_LAT, bb$ymax)

  # Process all 33 overlays
  out_ov_dir <- file.path("docs/assets/ebsa_overlays", code)
  dir.create(out_ov_dir, recursive = TRUE, showWarnings = FALSE)
  process_overlay_png(modern_png, file.path(out_ov_dir, "modern.webp"), frame, bb)

  ssps <- c("126", "245", "370", "585")
  decs <- seq(2020, 2090, by = 10)
  for (s in ssps) {
    for (d in decs) {
      src_p <- file.path(ebsa_dir, sprintf("%s_SSP%s_%dimage.png", code, s, d))
      out_w <- file.path(out_ov_dir, sprintf("%s_%d.webp", s, d))
      process_overlay_png(src_p, out_w, frame, bb)
    }
  }

  # Process 5 static reference figures (modern + 2090 for each SSP)
  out_st_dir <- file.path("docs/assets/ebsa_static", code)
  dir.create(out_st_dir, recursive = TRUE, showWarnings = FALSE)
  process_static_png(modern_png, file.path(out_st_dir, "modern.webp"))
  for (s in ssps) {
    src_p <- file.path(ebsa_dir, sprintf("%s_SSP%s_2090image.png", code, s))
    process_static_png(src_p, file.path(out_st_dir, sprintf("%s_2090.webp", s)))
  }

  # Build centroids object from xlsx
  sub_df <- xlsx_df[xlsx_df$EBSAcode == code, ]
  centroids <- list()
  for (r_i in seq_len(nrow(sub_df))) {
    s_key <- as.character(sub_df$SSP[r_i])
    d_key <- as.character(sub_df$Decadebegin[r_i])
    clon <- sub_df$Centroid_long[r_i]
    if (clon > 180) clon <- clon - 360
    clat <- sub_df$Centroid_lat[r_i]
    if (is.null(centroids[[s_key]])) centroids[[s_key]] <- list()
    centroids[[s_key]][[d_key]] <- c(round(clat, 4), round(clon, 4))
  }

  # Normalized GeoJSON feature
  feat$geometry$coordinates <- normalize_coords_rec(feat$geometry$coordinates)
  feat$properties <- list(
    id = code,
    name = ifelse(is.null(props$NAME), code, props$NAME),
    workshop = ifelse(is.null(props$Workshop), "High Seas", props$Workshop)
  )

  # Estimate zoom based on polygon span
  lat_span <- max(m_coords[, 2]) - min(m_coords[, 2])
  zoom_est <- if (lat_span > 20 || bb$wrap_360) 2L else if (lat_span > 8) 3L else 4L

  list(
    meta = list(
      id = code,
      name = ifelse(is.null(props$NAME), code, props$NAME),
      region = ifelse(is.null(props$Workshop), "High Seas", props$Workshop),
      regionCode = sub("_.*$", "", code),
      center = c(round(c_lat, 3), round(c_lon, 3)),
      zoom = zoom_est,
      bounds = list(c(round(ymin_c, 4), round(xmin_l, 4)), c(round(ymax_c, 4), round(xmax_l, 4))),
      centroids = centroids
    ),
    feature = feat
  )
}, mc.cores = min(8L, detectCores()))

meta_list <- setNames(lapply(results, `[[`, "meta"), codes)
features_list <- lapply(results, `[[`, "feature")

geojson_fc <- list(
  type = "FeatureCollection",
  features = features_list
)

write_json(meta_list, "docs/assets/data/ebsa_metadata.json", auto_unbox = TRUE)
write_json(geojson_fc, "docs/assets/data/ebsas_67.geojson", auto_unbox = TRUE)

cat("Syncing docs/assets -> assets...\n")
system("cp -R docs/assets/ebsa_overlays assets/")
system("cp -R docs/assets/ebsa_static assets/")
system("cp docs/assets/data/ebsa_metadata.json assets/data/ebsa_metadata.json")
system("cp docs/assets/data/ebsas_67.geojson assets/data/ebsas_67.geojson")
cat("Done!\n")
