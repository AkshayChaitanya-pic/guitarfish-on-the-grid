
# Guitarfish on the Grid

### Mapping Potential Trawl Exposure in Northern Australia

**Akshay Chaitanya Talachintala**  
Master of Marine Biology | James Cook University  
MB5370 – Techniques in Marine Science 1 | 2026

## Project Overview

This project investigates potential spatial exposure of the giant guitarfish (*Glaucostegus typus*) to commercial trawling in northern Australia.

The analysis integrates species distribution data, commercial fishing intensity, bathymetry and biodiversity occurrence records within a reproducible geospatial workflow developed in R.
![Potential spatial exposure of giant guitarfish to commercial trawling in northern Australia](figures/15_final_spatial_exposure_map.png)

*Spatial assessment of potential giant guitarfish exposure within the 2024 Northern Prawn Fishery footprint.*

## Research Objectives

- Quantify spatial overlap between the mapped species distribution and the Northern Prawn Fishery (NPF) fishing footprint.
- Refine potential habitat overlap using bathymetric constraints.
- Examine spatial overlap across relative fishing intensity classes.
- Contextualise potential exposure using independent species occurrence records.

## Data Sources

| Dataset | Source | Application |
| :--- | :--- | :--- |
| Northern Prawn Fishery relative fishing intensity, 2024 | ABARES | Commercial trawling footprint and relative intensity |
| Giant guitarfish distribution | CSIRO | Mapped species distribution |
| Global bathymetry | GEBCO | Depth-based habitat screening |
| Species occurrence records | OBIS | Independent occurrence context |

## Analytical Workflow

1. Spatial data ingestion and geometry validation.
2. Coordinate reference system harmonisation.
3. Species distribution and fishery footprint intersection.
4. Bathymetric screening of potential habitat overlap.
5. Coastal elevation and depth exclusion assessment.
6. Fishing intensity and occurrence analysis.
7. Scientific visualisation and spatial data export.

## Key Findings

| Spatial metric | Area (km²) | Percentage of mapped NPF footprint |
| :--- | ---: | ---: |
| Mapped NPF fishing footprint | 129,500.76 | 100% |
| Baseline species distribution overlap | 117,412.60 | 90.67% |
| Bathymetry-screened overlap | 114,303.89 | 88.27% |

Bathymetric screening retained substantial spatial overlap between the mapped giant guitarfish distribution and the NPF fishing footprint.

These findings identify areas of potential spatial exposure that may inform future fisheries monitoring and conservation research.

## Repository Structure

| Directory | Contents |
| :--- | :--- |
| `scripts/` | Sequential R scripts for spatial processing, analysis and visualisation |
| `figures/` | Scientific maps, analytical figures and diagnostic visualisations |
| `outputs/` | Spatial analysis results, statistical summaries and validation records |
| `guitarfish-on-the-grid.Rproj` | RStudio project configuration |

## Reproducibility

The analysis was developed in R using geospatial and statistical packages including:

- `sf` and `terra` — spatial data processing
- `dplyr` and `readr` — data manipulation
- `ggplot2` and `tidyterra` — scientific visualisation
- `here` — project-relative file management
- `rnaturalearth` — geographic reference layers

To reproduce the analysis:

1. Clone the repository and open the RStudio project.
2. Install the required R packages.
3. Obtain the original spatial datasets from their respective providers.
4. Configure input paths according to the source scripts.
5. Execute the numbered scripts sequentially.

Full reproduction requires access to the original spatial datasets.

## Scientific Limitations

- Spatial overlap represents potential exposure, not observed bycatch, mortality or individual encounter probability.
- Relative fishing intensity is not a direct measure of fishing-related mortality.
- The CSIRO distribution represents a broad expert-derived range rather than confirmed contemporary occupancy.
- Bathymetric screening is sensitive to coastal elevation uncertainty.
- OBIS occurrence records are spatially uneven and do not represent systematic abundance surveys.
- Temporal differences between datasets limit direct ecological inference.

## Conservation Relevance

This project demonstrates how fisheries datasets, species distribution information and environmental constraints can be integrated to support spatial conservation assessments of vulnerable marine megafauna.

---

*Marine megafauna · Spatial ecology · Fisheries interactions · Conservation science*

