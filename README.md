# climate-smart-mpas

An interactive dashboard visualizing climate-smart, dynamic Marine Protected Areas (MPAs) in the high seas. It explores how Ecologically or Biologically Significant Areas (EBSAs) will geographically shift due to climate change. Developed for the AGELESS project to support the BBNJ framework.

## Related Publication
This dashboard is the companion visualization tool for our manuscript:

> **"Climate change will displace habitats prioritised for marine protected areas in the high seas"**  
> *(Currently under review)*

Developed as part of the [AGELESS project](https://hifmb.de/research/projects/ageless-project/)

---

## Developer Notes: Connecting the External 16 GB XYZ Map-Tile Server

To keep the GitHub repository lightweight for GitHub Pages (`docs/`), precomputed high-resolution habitat suitability rasters across all 67 high-seas EBSAs, climate scenarios (`ssp126`, `ssp245`, `ssp370`), and decades (`2010`–`2100`) can be hosted on an external server as standard Web Mercator (`EPSG:3857`) XYZ tiles:

```text
https://<tile-server-domain>/xyz/{ebsa}/{scenario}/{decade}/{z}/{x}/{y}.png
```

In [`index.qmd`](index.qmd), the Leaflet controller automatically checks `window.AGELESS_TILE_SERVER`. Once your external tile server is online, set:

```js
window.AGELESS_TILE_SERVER = "https://your-tile-server.org/xyz";
```

and the **Decade beginning** slider (`2010`–`2100`), **EBSA**, and **Scenario** selectors will dynamically stream the corresponding XYZ tile layers into Leaflet.
