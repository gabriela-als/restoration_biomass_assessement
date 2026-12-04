# Biomass assessment in tropical forest restoration

Data and R code behind the figures of a systematic review of how aboveground
biomass (AGB) is estimated and reported in tropical and subtropical forest
restoration studies. The review covers 114 studies of restoration plantings
and naturally regenerating forests.

Author: Gabriela Albuquerque (gabrielalb.eam@gmail.com)

## Contents

```
data/
  extraction-rs-gabi-clean.csv                        data extracted from the 114 studies
  ecoregions_tropical_subtropical_simplified.geojson  tropical/subtropical ecoregions (map in fig-1)
R/
  setup.R          data loading, cleaning and shared palettes
  fig-4a-euler.R   Euler diagram for fig-4a (also runs on its own)
figures.qmd        all main and supplementary figures
fig-s6.qmd         fig-s6 only
fig-s8.qmd         fig-s8 only
figures/           rendered PNGs (600 dpi)
```

## Figures

| Figure | Content |
|---|---|
| fig-1 | Study locations, studies per country and plots per restoration age |
| fig-2 | Biomass assessment method and origin of the allometric equations |
| fig-3 | Most-used allometric equations |
| fig-4 | Tree variables used (DBH, height, wood density) and plant inclusion criteria |
| fig-5 | Wood density inclusion and provenance |
| fig-s2 | Previous land use |
| fig-s3 | Climate envelope of the study sites |
| fig-s4 | Most-used allometric equations per biome |
| fig-s5 | Reporting and type of AGB/AGC estimation error |
| fig-s6 | Below-ground compartments analysed |
| fig-s7 | AGB/AGC reporting and carbon conversion factor |
| fig-s8 | Level at which AGB is reported (species or plot) |

## Reproducing the figures

Requirements: R (>= 4.3) and Quarto (>= 1.4). Missing R packages are installed
on first run by `R/setup.R`.

From the repository root:

```bash
quarto render figures.qmd
```

This writes every figure to `figures/`. To rebuild a single supplementary
figure, render its own document, e.g. `quarto render fig-s6.qmd`.
fig-4a can also be produced alone with `Rscript R/fig-4a-euler.R`, which saves
PNG and SVG versions.

## Data

`extraction-rs-gabi-clean.csv` has one row per screened study (343). The 114
included studies are those with `status_final == "yes"`; only these are used
in the figures. Columns hold the variables extracted during the review: location, restoration method and age, biomass
assessment method, allometric equations and their origin, tree variables and
inclusion criteria, wood density source, carbon conversion factor, and how
estimation error was reported. Cells holding several values (multiple sites or
equations within a study) are separated by `;`.

The ecoregion layer is a simplified subset of the RESOLVE Ecoregions 2017
dataset (Dinerstein et al. 2017, *BioScience* 67: 534–545), restricted to
tropical and subtropical biomes.
