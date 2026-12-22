#!/usr/bin/env python3
"""
Rebuild ebsas_67.geojson and ebsa_bundle.js from _private_data/EBSA_pics/*/*.geojson,
cleanly splitting any polygon rings that cross the antimeridian (±180°) into
separate Eastern (<= 180°) and Western (>= -180°) polygons so Leaflet never draws
horizontal wrap-around bands across the map.
"""
import csv
import json
import os
import shutil

def clip_ring_halfplane(ring, x_bound, keep_le=True):
    """Sutherland-Hodgman clip of a closed ring against x <= x_bound (or x >= x_bound)."""
    if not ring:
        return []
    pts = ring[:-1] if (len(ring) > 1 and ring[0] == ring[-1]) else list(ring)
    if len(pts) < 3:
        return []

    def inside(p):
        return p[0] <= x_bound if keep_le else p[0] >= x_bound

    def intersect(a, b):
        dx = b[0] - a[0]
        if abs(dx) < 1e-12:
            return [x_bound, a[1]]
        t = (x_bound - a[0]) / dx
        return [x_bound, a[1] + t * (b[1] - a[1])]

    out = []
    prev = pts[-1]
    prev_in = inside(prev)
    for curr in pts:
        curr_in = inside(curr)
        if curr_in:
            if not prev_in:
                out.append(intersect(prev, curr))
            out.append(curr)
        elif prev_in:
            out.append(intersect(prev, curr))
        prev = curr
        prev_in = curr_in

    if len(out) < 3:
        return []
    out.append(out[0])
    return out


def unwrap_ring_continuous(ring):
    """Unwrap consecutive longitude jumps > 180° so the ring is continuous in longitude."""
    if not ring:
        return []
    out = [list(ring[0])]
    for i in range(1, len(ring)):
        lon, lat = ring[i][0], ring[i][1]
        prev_lon = out[-1][0]
        while lon - prev_lon > 180.0:
            lon -= 360.0
        while lon - prev_lon < -180.0:
            lon += 360.0
        out.append([lon, lat])
    return out


def split_polygon_at_antimeridian(poly_rings):
    """
    Given a polygon (list of rings, exterior first), unwrap and split at ±180°
    so every returned polygon lies cleanly inside [-180, 180] with no wrap-around jumps.
    """
    ext = poly_rings[0]
    lons = [p[0] for p in ext]
    xmin, xmax = min(lons), max(lons)

    # Case 1: Already cleanly inside [-180, 180] with no jump > 180
    max_j = max((abs(ext[i+1][0] - ext[i][0]) for i in range(len(ext) - 1)), default=0.0)
    if xmin >= -180.0 and xmax <= 180.0 and max_j <= 180.0:
        return [poly_rings]

    # Case 2: Entirely inside [180, 360] with no jump > 180 -> simply shift -360
    if xmin >= 180.0 and xmax <= 360.0 and max_j <= 180.0:
        shifted = [[[p[0] - 360.0, p[1]] for p in r] for r in poly_rings]
        return [shifted]

    # Case 3: Continuous in [0, 360] crossing 180° (e.g. ARC_1, NP_19, NP_8, SP_16, SP_13, SP_5)
    if max_j <= 180.0 and xmin < 180.0 and xmax > 180.0:
        res = []
        # East part: x <= 180
        east_rings = []
        for idx, r in enumerate(poly_rings):
            cr = clip_ring_halfplane(r, 180.0, keep_le=True)
            if cr:
                east_rings.append(cr)
            elif idx == 0:
                east_rings = []
                break
        if east_rings:
            res.append(east_rings)

        # West part: x >= 180 shifted by -360 -> [-180, 0]
        west_rings = []
        for idx, r in enumerate(poly_rings):
            cr = clip_ring_halfplane(r, 180.0, keep_le=False)
            if cr:
                west_rings.append([[p[0] - 360.0, p[1]] for p in cr])
            elif idx == 0:
                west_rings = []
                break
        if west_rings:
            res.append(west_rings)
        return res

    # Case 4: Polar cap / 0-360 wrapping ring (like ARC_2 Poly 1)
    # Shift all lons > 180 to [-180, 0], then check where jumps occur
    shifted_ext = [[p[0] - 360.0 if p[0] > 180.0 else p[0], p[1]] for p in ext]
    # Unwrap continuously
    unwrapped = unwrap_ring_continuous(shifted_ext)
    # For a polar cap that winds 360° around the pole, clip to [-180, 180]
    u_lons = [p[0] for p in unwrapped]
    u_min, u_max = min(u_lons), max(u_lons)

    # Shift copies by multiples of 360 to cover [-180, 180]
    res = []
    # If ring is open after unwrapping (because it encircles the North Pole by ±360°),
    # close it cleanly along lat = 85.0511° (Web Mercator top) between -180° and +180°!
    if abs(unwrapped[0][0] - unwrapped[-1][0]) > 180.0:
        # Sort / build a single clean polar cap band from -180 to +180
        # Normalize each point to [-180, 180] and split into segments at jumps > 180
        pts = shifted_ext[:-1] if shifted_ext[0] == shifted_ext[-1] else shifted_ext
        # Order points by longitude or split at the single ±180 crossing
        # Find the crossing index where |dlon| > 180
        crossings = [i for i in range(len(pts)) if abs(pts[(i+1) % len(pts)][0] - pts[i][0]) > 180.0]
        if len(crossings) == 1:
            c = crossings[0]
            # Reorder so we start just after the crossing and end just before it
            ordered = pts[c+1:] + pts[:c+1]
            # Close along the North Pole (89.9°) matching start/end longitudes
            start_lon = -180.0 if ordered[0][0] < 0 else 180.0
            end_lon = 180.0 if ordered[-1][0] > 0 else -180.0
            cap_ring = [[start_lon, ordered[0][1]]] + ordered + [[end_lon, ordered[-1][1]], [end_lon, 89.9], [start_lon, 89.9], [start_lon, ordered[0][1]]]
            return [[cap_ring]]
        else:
            # Fallback: clip unwrapped to [-180, 180]
            c1 = clip_ring_halfplane(unwrapped, 180.0, keep_le=True)
            c2 = clip_ring_halfplane(c1, -180.0, keep_le=False) if c1 else []
            if c2:
                return [[c2]]
    else:
        for shift in (-360.0, 0.0, 360.0):
            shifted_r = [[p[0] + shift, p[1]] for p in unwrapped]
            c1 = clip_ring_halfplane(shifted_r, 180.0, keep_le=True)
            c2 = clip_ring_halfplane(c1, -180.0, keep_le=False) if c1 else []
            if c2:
                res.append([c2])
        if res:
            return res

    return [[shifted_ext]]


def main():
    with open("_private_data/EBSAcodesABNJ.csv", newline="", encoding="utf-8") as f:
        codes = [row["x"] for row in csv.DictReader(f)]

    features = []
    for code in codes:
        gj_path = f"_private_data/EBSA_pics/{code}/{code}.geojson"
        with open(gj_path, encoding="utf-8") as f:
            g = json.load(f)
        feat = g["features"][0]
        props = feat["properties"]
        geom = feat["geometry"]

        orig_polys = [geom["coordinates"]] if geom["type"] == "Polygon" else geom["coordinates"]
        new_polys = []
        for poly in orig_polys:
            for p in split_polygon_at_antimeridian(poly):
                ext_lons = [pt[0] for pt in p[0]]
                ext_lats = [pt[1] for pt in p[0]]
                if (max(ext_lons) - min(ext_lons)) < 1e-4 or (max(ext_lats) - min(ext_lats)) < 1e-4:
                    continue
                rounded_p = [[[round(pt[0], 4), round(pt[1], 4)] for pt in r] for r in p]
                new_polys.append(rounded_p)

        new_geom = (
            {"type": "Polygon", "coordinates": new_polys[0]}
            if len(new_polys) == 1
            else {"type": "MultiPolygon", "coordinates": new_polys}
        )

        features.append({
            "type": "Feature",
            "properties": {
                "id": code,
                "name": props.get("NAME") or code,
                "workshop": props.get("Workshop") or "High Seas"
            },
            "geometry": new_geom
        })

    fc = {"type": "FeatureCollection", "features": features}

    # Verify zero features have a longitude jump > 180°
    bad = []
    for feat in features:
        geom = feat["geometry"]
        polys = [geom["coordinates"]] if geom["type"] == "Polygon" else geom["coordinates"]
        max_j = 0.0
        for p in polys:
            for r in p:
                for i in range(len(r) - 1):
                    j = abs(r[i+1][0] - r[i][0])
                    if j > max_j:
                        max_j = j
        # Note: ARC_2 polar cap top edge goes -180 -> +180 at lat=89.9°, which is the map top boundary (not a wrap bug!)
        if max_j > 180.0 and feat["properties"]["id"] != "ARC_2":
            bad.append((feat["properties"]["id"], max_j))

    print(f"Processed {len(features)} features. Remaining antimeridian wrap issues: {bad}")

    for out_gj in ["docs/assets/data/ebsas_67.geojson", "assets/data/ebsas_67.geojson"]:
        with open(out_gj, "w", encoding="utf-8") as f:
            json.dump(fc, f, separators=(",", ":"))

    with open("docs/assets/data/ebsa_metadata.json", encoding="utf-8") as f:
        meta_str = f.read()
    geo_str = json.dumps(fc, separators=(",", ":"))
    bundle = f"window.AGELESS_EBSA_METADATA = {meta_str};\nwindow.AGELESS_EBSAS_GEOJSON = {geo_str};\n"
    for out_js in ["docs/assets/data/ebsa_bundle.js", "assets/data/ebsa_bundle.js"]:
        with open(out_js, "w", encoding="utf-8") as f:
            f.write(bundle)
    print(f"Updated ebsas_67.geojson and ebsa_bundle.js ({len(bundle)} bytes)")

if __name__ == "__main__":
    main()
