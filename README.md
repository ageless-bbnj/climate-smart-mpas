# Climate-smart marine protected areas

Website for decision makers: how climate change is projected to alter habitat conditions in 67 ecologically or biologically significant marine areas (EBSAs), and what this means for planning protected areas under the BBNJ Agreement.

It accompanies the preprint

> Reddin et al. (2026). *Climate change will displace habitats prioritised for marine protected areas in the high seas.* Research Square. https://doi.org/10.21203/rs.3.rs-10333137/v1

and is part of the [AGELESS project](https://hifmb.de/research/projects/ageless-project/).

## How the site is built

It is a static site without a build tool. Edit the files in the main folder, then copy them to `docs/`, the folder GitHub Pages serves.

| File | Content |
|---|---|
| `index.html` | All texts and the page structure |
| `styles.css` | Design |
| `app.js` | Map, area list, charts and navigation |
| `assets/data/ebsa_data.js` | Numbers and outlines (generated) |
| `assets/ebsa_overlays/` | Habitat maps (generated) |

To look at it locally:

    python3 -m http.server 8000

and open http://localhost:8000. To publish, run

    sh scripts/publish.sh

then commit and push.

## Updating the data

The scripts need the source files in `_private_data/`, which is not part of the repository.

    Rscript scripts/build_ebsa_assets.R    # habitat maps from the source figures, about 1 minute
    Rscript scripts/build_site_data.R      # numbers from Table S7, outlines, overview map

- English area names are in `scripts/ebsa_names.csv`.
- After replacing maps, raise the number behind `?v=` in `app.js` (`mapUrl`), so that browsers load the new files.
- `build_site_data.R` stops if the headline numbers change (63, 52 and 38 of 67 areas; 23 stable, 34 changing, 10 likely lost). Then update the texts in `index.html` as well.

## Planning outlook

| Outlook | Rule (suitable area in the 2090s relative to the 2010s) |
|---|---|
| Stable | more than 87.5% left under SSP3-7.0 |
| Likely lost | less than 10% left under SSP2-4.5 |
| Changing | all others |

## Habitat centres

The site does not show the shift of the habitat centre. The centres in the source table have to be checked first.

## Sources

Outlines of land: Natural Earth (public domain). Map library: Leaflet.
