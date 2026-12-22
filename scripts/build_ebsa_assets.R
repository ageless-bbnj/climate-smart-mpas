#!/usr/bin/env Rscript
# ---------------------------------------------------------------------------
# Step 1 of 2: habitat map overlays
#
# Cuts the map area out of the source figures in _private_data/EBSA_pics and
# re-projects it to Web Mercator so that Leaflet can place it on a map.
#
#   Rscript scripts/build_ebsa_assets.R            all EBSAs
#   Rscript scripts/build_ebsa_assets.R NEA_14 ... only these
#
# Writes  assets/ebsa_overlays/<code>/{modern,<ssp>_<decade>}.webp
#         assets/data/overlay_bounds.json
# Then run scripts/build_site_data.R and scripts/publish.sh.
#
# Placement: the figures are terra plots with the colour bar on the right. The
# map area is the box between the FIRST and SECOND long vertical line; the
# third and fourth lines are the colour bar and must not be included. The
# geographic extent of the box is read from the axis ticks, not assumed.
# ---------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(png)
  library(jsonlite)
  library(parallel)
})

MERC_MAX_LAT <- 85.05112878
OUT_W   <- c(region = 720L, globe = 1380L)   # overlay width in pixels
SSPS    <- c("126", "245", "370")    # the scenarios analysed in the paper
DECADES <- seq(2020, 2090, by = 10)
LAND    <- c(214, 219, 224) / 255    # colour for cells without ocean data

merc_y     <- function(lat) log(tan(pi / 4 + lat * pi / 360))
merc_y_inv <- function(y) (2 * atan(exp(y)) - pi / 2) * 180 / pi

runs <- function(i) {                # consecutive indices -> start/end pairs
  if (!length(i)) return(matrix(0, 0, 2))
  t(sapply(split(i, cumsum(c(1, diff(i) > 1))), range))
}

extract_coords <- function(geom) {
  v <- unlist(geom$coordinates)
  matrix(v, ncol = 2, byrow = TRUE)
}

# Pixel position of the map box and of the axis ticks ------------------------
read_frame <- function(img) {
  black <- img[, , 1] < 0.05 & img[, , 2] < 0.05 & img[, , 3] < 0.05
  rs <- rowSums(black[, 1:1505])
  yl <- runs(which(rs > 0.95 * max(rs)))
  top <- yl[1, ]; bottom <- yl[nrow(yl), ]
  xl <- runs(which(colMeans(black[round(mean(top)):round(mean(bottom)), ]) > 0.98))
  stopifnot(nrow(xl) == 4)           # map left, map right, colour bar x 2
  left <- xl[1, ]; right <- xl[2, ]

  grey <- function(p) abs(p[, , 1] - p[, , 2]) < 0.02 & abs(p[, , 2] - p[, , 3]) < 0.02 &
                      p[, , 1] > 0.6 & p[, , 1] < 0.85
  tx <- runs(which(colMeans(grey(img[bottom[2] + 5:12, , 1:3])) > 0.9))
  ty <- runs(which(rowMeans(grey(img[, left[1] - 12:5, 1:3])) > 0.9))
  tx <- if (nrow(tx)) rowMeans(tx) else numeric(0)
  ty <- if (nrow(ty)) rowMeans(ty) else numeric(0)
  x0 <- mean(left); x1 <- mean(right); y0 <- mean(top); y1 <- mean(bottom)
  list(x0 = x0, x1 = x1, y0 = y0, y1 = y1,
       inner = c(left[2] + 1, right[1] - 1, top[2] + 1, bottom[1] - 1),
       tx = tx[tx > x0 - 1.5 & tx < x1 + 1.5], ty = ty[ty > y0 - 1.5 & ty < y1 + 1.5])
}

# Rough extent (EBSA + 2,500 km buffer, as in the paper), only used to know
# which round number each axis tick stands for --------------------------------
rough_extent <- function(xy, fr, d_m = 2500000) {
  delta <- d_m / 6371007
  lat <- xy[, 2]; lon <- xy[, 1]
  ymin <- max(-90, min(lat) - delta * 180 / pi)
  ymax <- min(90, max(lat) + delta * 180 / pi)
  dlon <- asin(pmin(1, sin(delta) / pmax(1e-6, cos(lat * pi / 180)))) * 180 / pi
  xmin <- min(lon - dlon); xmax <- max(lon + dlon)
  asp_px <- (fr$x1 - fr$x0) / (fr$y1 - fr$y0)
  k <- cos((ymin + ymax) / 2 * pi / 180) / (ymax - ymin)
  globe <- asp_px > 2.4 && abs(asp_px - 360 * k) < abs(asp_px - (xmax - xmin) * k)
  if (globe || (max(lon) > 180 && (xmin < 0 || xmax > 360 || xmax - xmin >= 359))) {
    xmin <- 0; xmax <- 360; globe <- TRUE
  } else if (max(lon) > 180) {
    xmin <- xmin - 360; xmax <- xmax - 360
  } else {
    xmin <- max(-180, xmin); xmax <- min(180, xmax)
  }
  list(x = c(xmin, xmax), y = c(ymax, ymin), globe = globe)
}

calibrate <- function(px, p0, p1, v) {   # v = rough values at p0 and p1
  steps <- c(1, 2, 5, 10, 20, 50)
  k  <- (v[2] - v[1]) / (p1 - p0)
  st <- steps[which.min(abs(log(steps / (abs(k) * mean(diff(px))))))]
  val <- round((v[1] + (px - p0) * k) / st) * st
  f <- lm(val ~ px)
  stopifnot(max(abs(resid(f))) < 0.06)
  unname(predict(f, data.frame(px = c(p0, p1))))
}

get_extent <- function(xy, fr) {
  r <- rough_extent(xy, fr)
  x <- if (r$globe) c(0, 360) else calibrate(fr$tx, fr$x0, fr$x1, r$x)
  if (length(fr$ty) >= 2) {
    y <- calibrate(fr$ty, fr$y0, fr$y1, r$y)
  } else {
    # One tick only: use the fixed aspect ratio of the plot (1 / cos(mid latitude))
    tick <- round((r$y[1] + (fr$ty[1] - fr$y0) * diff(r$y) / (fr$y1 - fr$y0)) / 50) * 50
    share <- (fr$ty[1] - fr$y0) / (fr$y1 - fr$y0)
    ratio <- (fr$y1 - fr$y0) / (fr$x1 - fr$x0) * diff(x)
    gap <- function(span) span - ratio * cos((tick + span * (share - 0.5)) * pi / 180)
    span <- uniroot(gap, c(5, 170))$root
    y <- c(tick + span * share, tick - span * (1 - share))
  }
  list(w = x[1], e = x[2], n = min(90, y[1]), s = max(-90, y[2]),
       n_raw = y[1], s_raw = y[2], globe = r$globe,
       check = max(abs(c(x - r$x, y - r$y))))
}

write_overlay <- function(src, out, fr, ex) {
  img <- readPNG(src)[, , 1:3]
  n <- min(MERC_MAX_LAT, ex$n); s <- max(-MERC_MAX_LAT, ex$s)
  w <- OUT_W[[if (ex$globe) "globe" else "region"]]
  h <- round(w * (merc_y(n) - merc_y(s)) / ((ex$e - ex$w) * pi / 180))
  lat <- merc_y_inv(seq(merc_y(n), merc_y(s), length.out = 2 * h + 1)[2 * seq_len(h)])
  lon <- ex$w + (seq_len(w) - 0.5) / w * (ex$e - ex$w)
  px <- fr$x0 + (lon - ex$w) / (ex$e - ex$w) * (fr$x1 - fr$x0)
  py <- fr$y0 + (ex$n_raw - lat) / (ex$n_raw - ex$s_raw) * (fr$y1 - fr$y0)
  px <- pmin(fr$inner[2], pmax(fr$inner[1], round(px)))
  py <- pmin(fr$inner[4], pmax(fr$inner[3], round(py)))
  o <- img[py, px, ]
  land <- o[, , 1] > 0.97 & o[, , 2] > 0.97 & o[, , 3] > 0.97
  for (ch in 1:3) { p <- o[, , ch]; p[land] <- LAND[ch]; o[, , ch] <- p }
  tmp <- tempfile(fileext = ".png")
  writePNG(o, tmp)
  st <- system2("cwebp", c("-q", "75", "-m", "6", tmp, "-o", out, "-quiet"))
  unlink(tmp)
  if (st != 0) stop("cwebp failed: ", out)
}

# ---------------------------------------------------------------------------
all_codes <- read.csv("_private_data/EBSAcodesABNJ.csv")$x
codes <- commandArgs(trailingOnly = TRUE)
if (!length(codes)) codes <- all_codes

res <- mclapply(codes, function(code) {
  dir <- file.path("_private_data/EBSA_pics", code)
  gj <- fromJSON(file.path(dir, paste0(code, ".geojson")), simplifyVector = FALSE)
  baseline <- file.path(dir, paste0(code, "modernimage.png"))
  fr <- read_frame(readPNG(baseline))
  ex <- get_extent(extract_coords(gj$features[[1]]$geometry), fr)
  out <- file.path("assets/ebsa_overlays", code)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write_overlay(baseline, file.path(out, "modern.webp"), fr, ex)
  for (s in SSPS) for (d in DECADES)
    write_overlay(file.path(dir, sprintf("%s_SSP%s_%dimage.png", code, s, d)),
                  file.path(out, sprintf("%s_%d.webp", s, d)), fr, ex)
  list(s = round(max(-MERC_MAX_LAT, ex$s), 4), w = round(ex$w, 4),
       n = round(min(MERC_MAX_LAT, ex$n), 4), e = round(ex$e, 4), check = ex$check)
}, mc.cores = max(1L, min(6L, detectCores() - 2L)), mc.preschedule = FALSE)

bad <- vapply(res, inherits, logical(1), "try-error")
if (any(bad)) stop("Failed: ", paste(codes[bad], collapse = ", "), "\n", res[[which(bad)[1]]])
names(res) <- codes
cat("Largest correction to the rough extent (degrees):",
    round(max(sapply(res, `[[`, "check")), 2), "\n")

f <- "assets/data/overlay_bounds.json"
old <- if (file.exists(f)) fromJSON(f, simplifyVector = FALSE) else list()
for (k in codes) old[[k]] <- res[[k]][c("s", "w", "n", "e")]
write_json(old[intersect(all_codes, names(old))], f, auto_unbox = TRUE, digits = 6)
cat("Wrote", length(codes) * (1 + length(SSPS) * length(DECADES)), "overlays\n")
