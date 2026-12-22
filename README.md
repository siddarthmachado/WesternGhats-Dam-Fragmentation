[Download GitHub README.md](https://github.com/user-attachments/files/36719752/Download.GitHub.README.md)
# Western Ghats Dam Fragmentation

Reproducible R analyses of dam development, river-basin fragmentation, and freshwater fish biodiversity in the Western Ghats, India. This repository accompanies the Jumani et al. manuscript prepared for *Science of the Total Environment* (STOTEN).

## Repository contents

The `Scripts/` directory contains three analysis scripts (see the filenames in that folder):

| Script | Analysis | Outputs |
|---|---|---|
| Script 1. Descriptive statistics and trends | Counts of existing and proposed dams by flow direction; overlap with protected areas and other conservation areas; dam density per 100 km of river length | Dam trends lollipop plot |
| Script 2. Basin fragmentation (CARFI) | Basin-level precipitation-weighted catchment area fragmentation index (CARFI), including small hydropower contributions | Basin CARFI comparisons and maps (Figures 4, 5, 7) |
| Script 3. Dam density and fish richness | Increase in dam density from existing to future scenarios versus fish richness per 100 km of river length | Bubble plot (Figure 6) |

The scripts use standardized field names in the publication GeoPackage. They are intended to reproduce the analyses and figures, subject to the input and spatial-layer requirements below.

## Data availability

The analytical dataset is deposited separately on Zenodo:

**Zenodo dataset:** [Western Ghats dam dataset, record 25503461](https://zenodo.org/records/25503461) **(draft; public access and DOI pending publication).**

The dataset contains `WG_river_origin_dams.gpkg`, with two layers:

- `dams`: Dam point locations and attributes, with standardized lowercase field names.
- `fish_rich_by_basin`: Nonspatial basin-level fish richness and river-length attributes.

The **Zenodo README contains the integrated data dictionary**, field definitions, and dataset metadata. There is no separate data-dictionary CSV.

Once the Zenodo record is published, replace the draft record link above with the persistent DOI: `[Zenodo DOI to be added]`.

## Reproducing the analyses

1. Download this repository and the GeoPackage from the published Zenodo record.
2. Place the GeoPackage at `data/WG_river_origin_dams.gpkg` relative to the working project directory.
3. Open R or RStudio with the repository root as the working directory. Install the packages imported by each script (notably `sf`, `tidyverse`, and the figure-specific plotting packages).
4. Run the scripts in numerical order. Create the `outputs/` directory if the scripts do not create it automatically.
5. Compare outputs against the figures and statistics in the associated manuscript.

Example data loading:

```r
library(sf)

gpkg_path <- "data/WG_river_origin_dams.gpkg"
dams <- st_read(gpkg_path, layer = "dams")
basin_data <- st_read(gpkg_path, layer = "fish_rich_by_basin")
```

### Additional spatial inputs for CARFI mapping

The basin CARFI map (Figure 5) requires basin polygons and a clipped river network, which **are not distributed** in this repository or the Zenodo GeoPackage. Users must obtain compatible basin and river-network layers and prepare them using the documented spatial processing procedure. The original workflow uses basin boundaries derived from HydroSHEDS conditioned elevation data and a filtered HydroRIVERS network. Source versions, projections, basin IDs, river selection thresholds, and any manually adjusted label placements can affect the map's appearance. Figures based solely on tabular dam and basin data do not require these additional spatial layers.

## Analytical definitions and caveats

- The **existing** scenario includes dams classified as Existing (and Commissioned where specified in the relevant script); the **future** scenario includes existing plus proposed dams. Consult individual scripts for exact status handling.
- Saddle dams were excluded in the relevant analyses. Dams lacking a basin assignment cannot contribute to basin-level calculations.
- Dam density is expressed as dams per 100 km of river length. For the east/west trends comparison, both scenarios use the **same river-length denominator**, derived from basins containing existing or proposed dams. Basin-level density comparisons use each basin's river length.
- CARFI is calculated as `100 * sum(catchment_area_km2 * catchment_map_mm) / (basin_area_km2 * basin_map_mm)` for the applicable dam subset. It can exceed 100 when upstream catchments overlap and should not be interpreted as unique basin area affected.
- Conservation-area indicators are binary spatial classifications (`1` = inside/intersecting, `0` = outside).
- Differences from manuscript figures may arise from input revisions, missing basin assignments, or differences in locally supplied spatial layers. Verify the numerical results before claiming exact reproduction.

## Citation

If you use the data or analytical scripts provided through
this repository, please cite the relevant resources below.

### Associated publication

Jumani et al. (2026). [Full manuscript title and publication
DOI to be added upon publication.]

### Dataset

Jumani, S., Machado, S., & Rao, S. (2026).
*Western Ghats Dam Inventory: Existing and Proposed Dams*
(Version 1.0) [Dataset]. Zenodo.

https://doi.org/10.5281/zenodo.25503461

### Code

Machado, S. (2026).
*Western Ghats Dam Fragmentation: R scripts for analyzing
dam development, river fragmentation, and fish biodiversity*
[Computer code]. GitHub.

https://github.com/siddarthmachado/WesternGhats-Dam-Fragmentation

## License and provenance

### Code license

The R scripts in this repository are distributed under the
MIT License. See the LICENSE file for details.

Users may freely use, modify, and redistribute the code
under the terms of this license.

If these scripts contribute to a scientific publication,
please cite the associated code repository and manuscript.

### Data provenance and licensing

The dam inventory and associated basin-level biodiversity
data are archived separately on Zenodo:

https://doi.org/10.5281/zenodo.25503461

The accompanying Zenodo README provides the integrated
data dictionary, original data sources, processing methods,
and attribute definitions.

Please consult the Zenodo dataset documentation for
applicable data licensing and attribution requirements.

## Contact

**Siddarth Machado**

GitHub: https://github.com/siddarthmachado
