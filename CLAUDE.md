# cities-heat-resilient-infrastructure

R pipeline that generates heat-resilient infrastructure scenarios (trees, cool roofs, shade
structures, combinations), runs the thermal comfort model on them and calculates metrics.
Setup, plan syntax and examples are in `README.md`; read it before running anything.

**This repository is public.** Do not commit private notes, internal documents, credentials or
unpublished results.

## Before you run anything

- `run-scenarios.R` writes live data to `s3://wri-cities-tcm/city_projects/`. Most steps overwrite
  existing files without checking. Ask before any run or script that writes to the bucket.
- `tiling-scripts/testing.R` is a scratch script that also writes to the bucket. Don't run, tidy or
  commit it unless asked.
- AWS uses the `cities-data-dev` profile. If the login has expired, ask the user to sign in.

## Where things are

| Path | What it does |
| --- | --- |
| `run-scenarios.R` | Entry point: reads a plan, then generates, runs and processes each scenario |
| `tiling-scripts/trees-functions.R`, `tiling-scripts/n-trees-uniform.R` | Place trees |
| `tiling-scripts/cool-roofs-functions.R` | Cool roof albedo and the air temperature change |
| `tiling-scripts/park-shade-functions.R`, `scenario-generation/park-shade-structures/` | Place shade structures |
| `tiling-scripts/combo-functions.R` | Combine cool roofs and trees |
| `tiling-scripts/CTCM-functions.R` | Prepare, run and upload thermal comfort model runs |
| `tiling-scripts/post-processing-functions.R` | Build map layers and changes from baseline |
| `tiling-scripts/metrics-functions.R` | Calculate metrics |
| `utils/utci.R` | UTCI and heat stress categories |

`old-scripts/` is an archive. Don't use it as a guide to current behavior.

Bucket layout: `city_projects/{city}/{aoi}/scenarios/{infra}/{scenario}/{tile}/`, with model inputs in
`raster_files`, model outputs in `tcm_results` and map layers in `ccl_layers`.

## Related repositories

- [cities-thermal-comfort-modeling](https://github.com/wri/cities-thermal-comfort-modeling) (CTCM): the SOLWEIG thermal comfort model this pipeline runs
- [cities-OpenUrban](https://github.com/wri/cities-OpenUrban): land cover and the opportunity layers that tree scenarios need

## Conventions

- **Albedo** is 0-1. **Reflectivity** is 0-100. Older layers don't always follow this, so check a
  layer's values before doing math with it.
- Standard hours are 12:00, 15:00 and 18:00 local time (`1200`, `1500`, `1800`).
- CTCM `Shadow` rasters: 1 = sun, 0 = building shade, between 0 and 1 = shade from trees or
  structures. The `shade-*` layers recode these to 0 = sun, 1 = building shade, 2 = tree or structure shade.
- Cities are in both hemispheres. Don't assume June-August summers or that the sun is to the south.

## Known model limits

- CTCM always lets 3% of direct sun through trees in leaf. The transmissivity setting doesn't change that.
- Tree canopies are solid from a quarter of their height up. Shade structures go in as 2.4 m trees,
  so their shade is the wrong size at some hours.
- The model leaves out cooling from evaporation, indoor temperature, and wind changes around
  buildings and trees.
- Results after sunset don't show heat stored in pavement and walls.

## Before you say something can't be done

Check for existing work first: branches (`git branch -a`), open pull requests and saved notes.
Say what you checked and what you are assuming, especially in anything meant for city partners.
