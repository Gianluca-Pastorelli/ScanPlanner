# ScanPlanner

## Macro-Analysis Scan Planner

ScanPlanner is an interactive R Shiny application for planning large-area analytical scans of paintings and other flat objects.

## Features

- Calculation of the required number of scans in X and Y.
- Comparison of two possible scanning orientations.
- Recommendation of the optimal scanning orientation.
- Calculation of additional acquired area due to scan overlap.
- Estimation of the total number of acquired points.
- Estimation of total acquisition time, including overhead.
- Interactive sliders and synchronised numerical input fields.

## Requirements

- R
- Shiny

Install the required R package if necessary:

```r
install.packages("shiny")
```

## Running the application

Open `app.R` in RStudio and click **Run App**.

Alternatively, run the following command from the R console while in the application directory:

```r
shiny::runApp()
```

## Input parameters

| Parameter | Unit | Range | Default |
|---|---|---|---|
| Painting height | mm | 1–3000 | 1 |
| Painting width | mm | 1–3000 | 1 |
| Scanner height | mm | 1–2000 | 450 |
| Scanner width | mm | 1–2000 | 600 |
| Resolution | mm | 0.01–5 | 0.1 |
| Acquisition time per point | s | 0–10 | 0.04 |
| Overhead per point | s | 0–5 | 0 |
| Overlap between scans | mm | 0–500 | 0 |

## Applications

ScanPlanner is intended for planning macro-scale analytical measurements, including:

- Macro X-ray fluorescence (MA-XRF)
- Macro X-ray diffraction (MA-XRD)
- Hyperspectral imaging
- Other raster-based scanning techniques

## Limitations

Acquisition times are estimates based on the selected parameters and the implemented overlap-area model. Actual acquisition times may vary depending on instrument-specific factors and scanning conditions.

## License

ScanPlanner is released under the MIT License.
See the [LICENSE](LICENSE) file for details.
