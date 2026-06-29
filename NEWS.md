# NEWS for pHOptode

## pHOptode 1.0.0 (2026-06-29)

### New Features
- First release of pHOptode package
- Interactive Shiny GUI with 5-tab workflow
- Multi-channel fluorescence image loading (JPG/PNG/TIF)
- Resolution calibration (pixels to mm)
- Interactive calibration curve building with Boltzmann sigmoid fitting
  - Single-site sigmoid: y = m2 + (m1-m2)/(1+exp((pH-pKa)/b))
  - Double-site sigmoid: y = m2 + A1/(1+exp((pH-pKa1)/b1)) + A2/(1+exp((pH-pKa2)/b2))
- pH distribution raster computation with rotation and cropping
- Adjustable colorbar (palette, min/max, n colors, reverse)
- Point value extraction with radius buffer and live data table
- Line transect extraction along user-defined polylines
- Data export (pH GeoTIFF, point CSV, profile CSV)
- Dynamic range calculation (10%-90% response)
- Perpendicular line creation for cross-section analysis
