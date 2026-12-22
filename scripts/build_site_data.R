#!/usr/bin/env Rscript
# ---------------------------------------------------------------------------
# Step 2 of 2: numbers, names and outlines for the website
#
#   Rscript scripts/build_site_data.R
#
# Reads   Table S7 (_private_data), scripts/ebsa_names.csv,
#         assets/data/overlay_bounds.json, the EBSA outlines, and Natural Earth
#         1:110m land (public domain, scripts/ne_110m_land.geojson)
# Writes  assets/data/ebsa_data.js        everything the page needs
#         assets/data/ebsa_summary.csv    the download on the "Study" page
#         assets/img/overview_map.svg     the map on the Overview page
#
# Planning outlook, thresholds as in the discussion of the paper:
#   stable   > 87.5 % of the suitable area left in the 2090s under SSP3-7.0
#   lost     < 10 %   of the suitable area left in the 2090s under SSP2-4.5
#   changing all others
# ---------------------------------------------------------------------------
suppressPackageStartupMessages({
  library(jsonlite)
  library(readxl)
})
SSPS    <- c("126", "245", "370")
DECADES <- seq(2010, 2090, by = 10)
REGIONS <- c(ARC = "Arctic", ETTP = "Eastern Tropical and Temperate Pacific", MED = "Mediterranean",
             NP = "North Pacific", NEIO = "North-East Indian Ocean", NWA = "North-West Atlantic",
             NWIO = "North-West Indian Ocean", SEA = "South-East Atlantic", SIO = "Southern Indian Ocean",
             SP = "Western South Pacific", WC = "Western Mid-Atlantic and Wider Caribbean",
             NEA = "North-East Atlantic")
COLOURS <- c(stable = "#1f7fb8", changing = "#e8a317", lost = "#a4243b")

codes  <- read.csv("_private_data/EBSAcodesABNJ.csv")$x
names_ <- read.csv("scripts/ebsa_names.csv", encoding = "UTF-8")
s7     <- as.data.frame(read_excel("_private_data/Table_S7.FullEBSAResponses.xlsx", sheet = 1))
bounds <- fromJSON("assets/data/overlay_bounds.json", simplifyVector = FALSE)
split_ <- fromJSON("assets/data/ebsas_67.geojson", simplifyVector = FALSE)$features
names(split_) <- vapply(split_, function(f) f$properties$id, "")
stopifnot(setequal(names_$code, codes), setequal(names(bounds), codes), setequal(s7$EBSAcode, codes))

num <- function(x) suppressWarnings(as.numeric(x))

# Outlines -------------------------------------------------------------------
polys_of <- function(g) {
  P <- if (g$type == "Polygon") list(g$coordinates) else g$coordinates
  lapply(P, function(p) lapply(p, function(r) matrix(unlist(r), ncol = 2, byrow = TRUE)))
}
simplify <- function(xy, tol) {         # Douglas-Peucker
  n <- nrow(xy); if (n < 5) return(xy)
  keep <- logical(n); keep[c(1, n)] <- TRUE
  far <- which.max((xy[, 1] - xy[1, 1])^2 + (xy[, 2] - xy[1, 2])^2); keep[far] <- TRUE
  stack <- list(c(1, far), c(far, n))
  while (length(stack)) {
    s <- stack[[length(stack)]]; stack[[length(stack)]] <- NULL
    if (s[2] - s[1] < 2) next
    i <- (s[1] + 1):(s[2] - 1); a <- xy[s[1], ]; b <- xy[s[2], ]
    d <- b - a; L <- sqrt(sum(d^2))
    dist <- if (L < 1e-9) sqrt((xy[i, 1] - a[1])^2 + (xy[i, 2] - a[2])^2) else
      abs(d[1] * (a[2] - xy[i, 2]) - (a[1] - xy[i, 1]) * d[2]) / L
    k <- which.max(dist)
    if (dist[k] > tol) { keep[i[k]] <- TRUE; stack <- c(stack, list(c(s[1], i[k]), c(i[k], s[2]))) }
  }
  xy[keep, , drop = FALSE]
}
area <- function(r) abs(sum(r[, 1] * c(r[-1, 2], r[1, 2]) - c(r[-1, 1], r[1, 1]) * r[, 2])) / 2
flat <- function(r, d) as.vector(t(round(r, d)))

outline <- function(code) {
  g  <- fromJSON(file.path("_private_data/EBSA_pics", code, paste0(code, ".geojson")), simplifyVector = FALSE)
  P  <- polys_of(g$features[[1]]$geometry)
  if (any(vapply(P, function(p) any(abs(diff(p[[1]][, 1])) > 180), NA)))   # polar cap (ARC_2)
    P <- polys_of(split_[[code]]$geometry)
  x  <- range(unlist(lapply(P, function(p) p[[1]][, 1])))
  sh <- if (mean(x) > 180) -360 else 0
  P  <- lapply(P, lapply, function(r) { r[, 1] <- r[, 1] + sh; r })
  x  <- x + sh; y <- range(unlist(lapply(P, function(p) p[[1]][, 2])))
  tol <- min(0.05, max(0.004, sqrt(diff(x)^2 + diff(y)^2) / 500))
  P <- lapply(P, lapply, simplify, tol)
  A <- vapply(P, function(p) area(p[[1]]), 0)
  P <- P[A > max(A) * 1e-4]
  # Edges on the date line (or at the top of the map) are cuts, not boundaries
  cut <- function(r) { n <- nrow(r); a <- r[-n, , drop = FALSE]; b <- r[-1, , drop = FALSE]
    on <- function(v) abs(abs(v) - 180) < 0.002
    (on(a[, 1]) & on(b[, 1])) | (a[, 2] > 85 & b[, 2] > 85) }
  rings <- unlist(P, recursive = FALSE)
  lines <- NULL
  if (any(unlist(lapply(rings, cut)))) {
    lines <- list()
    for (r in rings) {
      ok <- !cut(r); g <- cumsum(c(TRUE, diff(ok) != 0))
      for (k in unique(g[ok])) { i <- which(g == k); lines <- c(lines, list(flat(r[c(i, max(i) + 1), ], 3))) }
    }
    mid <- mean(x)                      # let the two halves overlap a little
    P <- lapply(P, lapply, function(r) { c_ <- abs(abs(r[, 1]) - 180) < 0.002 & diff(range(x)) < 359
      r[c_, 1] <- r[c_, 1] + sign(r[c_, 1] - mean(range(r[, 1]))) * 0.05; r })
  }
  list(poly = lapply(P, function(p) lapply(p, flat, 3)), line = lines,
       box = round(c(max(y[1], -85), x[1], min(y[2], 85), x[2]), 3))
}

# Numbers --------------------------------------------------------------------
site <- function(code) {
  d <- s7[s7$EBSAcode == code, ]; b <- d[num(d$SSP) == 0, ]
  stopifnot(nrow(b) == 1)
  series <- function(col, base, f = identity, digits) setNames(lapply(SSPS, function(s) {
    v <- num(d[num(d$SSP) == num(s), ][match(DECADES[-1], d$Decadebegin[num(d$SSP) == num(s)]), col])
    stopifnot(!anyNA(v)); round(c(base, f(v)), digits) }), SSPS)
  pct <- function(v) 100 * exp(v)
  inside <- series("Area_above_threshold_innerLR", 100, pct, 3)
  o <- outline(code); img <- unlist(bounds[[code]][c("s", "w", "n", "e")], use.names = FALSE)
  end <- vapply(inside, function(v) v[9], 0)
  outlook <- if (end[["370"]] > 87.5) "stable" else if (end[["245"]] < 10) "lost" else "changing"
  n <- names_[names_$code == code, ]
  list(id = code, name = n$display_name, cbd = n$cbd_title,
       region = REGIONS[[sub("_.*", "", code)]], outlook = outlook,
       abnj = round(b$PCT_ABNJ, 1), km2 = round(b$Area_km2),
       mark = round(b[["Maximum.training.sensitivity.plus.specificity.Cloglog.threshold"]], 3),
       box = o$box, img = img,
       inside = inside, wide = series("Area_above_thresholdLR", 100, pct, 3),
       suit = series("Mean_inner", num(b$Mean_inner), digits = 3),
       poly = o$poly, line = o$line)
}
sites <- lapply(codes, site)
sites <- sites[order(vapply(sites, `[[`, "", "region"), vapply(sites, `[[`, "", "name"))]
outlook <- vapply(sites, `[[`, "", "outlook")
print(table(outlook))
half <- vapply(SSPS, function(s) sum(vapply(sites, function(x) x$inside[[s]][9] >= 50, NA)), 0)
cat("Keep at least half in the 2090s:", paste0(SSPS, "=", half, "/67", collapse = "  "), "\n")
stopifnot(all(half == c(63, 52, 38)), sum(outlook == "stable") == 23, sum(outlook == "lost") == 10)

land <- unlist(lapply(fromJSON("scripts/ne_110m_land.geojson", simplifyVector = FALSE)$features,
                      function(f) polys_of(f$geometry)), recursive = FALSE)
js <- function(x) toJSON(x, auto_unbox = TRUE, digits = 6, null = "null")
writeLines(c("/* Generated by scripts/build_site_data.R - do not edit by hand */",
             paste0("window.EBSA_DATA=", js(list(decades = DECADES, sites = sites)), ";"),
             paste0("window.LAND_DATA=", js(lapply(land, function(p) lapply(p, flat, 2))), ";")),
           "assets/data/ebsa_data.js", useBytes = TRUE)

LAB <- c(stable = "Stable", changing = "Changing", lost = "Likely lost")
csv <- do.call(rbind, lapply(sites, function(x) data.frame(
  code = x$id, name = x$name, official_cbd_title = x$cbd, region = x$region,
  planning_outlook = LAB[[x$outlook]], area_km2 = x$km2, percent_beyond_national_jurisdiction = x$abnj,
  suitable_area_left_2090s_low_percent = round(x$inside[["126"]][9], 1),
  suitable_area_left_2090s_medium_percent = round(x$inside[["245"]][9], 1),
  suitable_area_left_2090s_high_percent = round(x$inside[["370"]][9], 1))))
write.csv(csv, "assets/data/ebsa_summary.csv", row.names = FALSE, na = "", fileEncoding = "UTF-8")

# Overview map (Equal Earth projection) ----------------------------------------
ee <- function(xy) {
  t <- asin(sqrt(3) / 2 * sin(xy[, 2] * pi / 180)); l <- xy[, 1] * pi / 180
  A <- c(1.340264, -0.081106, 0.000893, 0.003796)
  x <- 2 * sqrt(3) * l * cos(t) / (3 * (9 * A[4] * t^8 + 7 * A[3] * t^6 + 3 * A[2] * t^2 + A[1]))
  y <- A[4] * t^9 + A[3] * t^7 + A[2] * t^3 + A[1] * t
  cbind(500 + x / 2.7066 * 500, 246 - y / 2.7066 * 500)
}
path <- function(r) paste0("M", paste(apply(round(ee(r), 1), 1, paste, collapse = ","), collapse = "L"), "Z")
lat <- seq(-63, 90, 3)
sea <- path(rbind(cbind(-180, lat), cbind(180, rev(lat))))
low <- ee(cbind(0, -63))[2]
svg <- c(sprintf('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 1000 %d">', ceiling(low)),
         sprintf('<clipPath id="c"><path d="%s"/></clipPath><path d="%s" fill="#e6eef5"/><g clip-path="url(#c)">', sea, sea),
         sprintf('<path fill="#c3cbd3" d="%s"/>',
                 paste(vapply(land, function(p) path(simplify(p[[1]], 0.15)), ""), collapse = "")))
for (x in sites[order(-vapply(sites, `[[`, 0, "km2"))]) {
  P <- polys_of(split_[[x$id]]$geometry)
  d <- paste(unlist(lapply(P, function(p) { r <- simplify(p[[1]], 0.12)
    if (nrow(r) > 3 && area(r) > 0.05) path(r) })), collapse = "")
  col <- COLOURS[[x$outlook]]
  if (nchar(d)) svg <- c(svg, sprintf('<path fill="%s" fill-opacity=".9" stroke="#fff" stroke-width=".6" d="%s"/>', col, d))
  if (x$km2 < 1.5e5) { c_ <- ee(cbind(mean(x$box[c(2, 4)]), mean(x$box[c(1, 3)])))
    svg <- c(svg, sprintf('<circle cx="%.1f" cy="%.1f" r="5" fill="%s" stroke="#fff" stroke-width="1.2"/>', c_[1], c_[2], col)) }
}
writeLines(c(svg, "</g></svg>"), "assets/img/overview_map.svg")
cat("ebsa_data.js", round(file.size("assets/data/ebsa_data.js") / 1024), "kB; overview_map.svg",
    round(file.size("assets/img/overview_map.svg") / 1024), "kB\n")

# Preview picture for links shared in e-mails and social media -------------------
png("assets/img/share.png", width = 1200, height = 630, type = "quartz", antialias = "subpixel")
par(mar = c(0, 0, 0, 0), family = "Helvetica", bg = "white", xaxs = "i", yaxs = "i")
plot(NA, xlim = c(0, 1200), ylim = c(630, 0), axes = FALSE, xlab = "", ylab = "")
put <- function(r) { p <- ee(r); cbind(p[, 1] * 1.02 + 90, p[, 2] * 1.02 + 150) }
draw <- function(r, ...) { p <- put(r); polygon(p[, 1], p[, 2], ...) }
draw(rbind(cbind(-180, lat), cbind(180, rev(lat))), col = "#e6eef5", border = NA)
for (p in land) if (max(p[[1]][, 2]) > -60) draw(p[[1]], col = "#c3cbd3", border = NA)
for (x in sites[order(-vapply(sites, `[[`, 0, "km2"))]) {
  for (p in polys_of(split_[[x$id]]$geometry)) draw(simplify(p[[1]], 0.12), col = COLOURS[[x$outlook]], border = NA)
  if (x$km2 < 1.5e5) { c_ <- put(cbind(mean(x$box[c(2, 4)]), mean(x$box[c(1, 3)])))
    points(c_[1], c_[2], pch = 21, bg = COLOURS[[x$outlook]], col = "white", cex = 1.6) }
}
rect(0, 598, 1200, 630, col = "white", border = NA)
text(50, 48, "Climate-smart marine protected areas", adj = c(0, 0.5), cex = 3.6, font = 2, col = "#0f2942")
at <- c(50, 410, 830)
for (i in 1:3) {
  points(at[i] + 10, 110, pch = 19, cex = 2.4, col = COLOURS[i])
  text(at[i] + 32, 110, c("23 stable", "34 changing", "10 likely lost")[i], adj = c(0, 0.5), cex = 2.3, col = "#14263a")
}
invisible(dev.off())
