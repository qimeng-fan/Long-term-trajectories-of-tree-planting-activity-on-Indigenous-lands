Code used to reproduce the analyses and figures for the manuscript
“Long-term trajectories of tree-planting activity on Indigenous lands”.

This repository covers the R workflow starting from the outputs generated in ArcGIS.
Raw datasets and large intermediate spatial files are not included.
The preceding ArcGIS processing steps are described in arcgis_ehsa.txt.

R workflow

1. Summarize planting trajectory classes and their distribution inside and outside IPL.
2. Screen country–trajectory combinations with sufficient observations and fit country-level DoubleML models.
3. Apply reliability checks to successfully fitted models.
4. Construct the Conflict Pressure Index (CPI) from EJAtlas records.
5. Analyse CPI overlap and run model robustness and spatial-scale sensitivity checks.
6. Produce the manuscript figures.


Software

The analysis used ArcGIS Pro 3.0.2 for the space-time cube and Emerging Hot Spot Analysis (EHSA)
workflow, and R 4.4.2 (2024-10-31 ucrt), x86_64-w64-mingw32/x64, for the subsequent analyses.

Data sources and access information are provided in the Supplementary Information.

Input paths are defined in config.R.

The DML analysis uses six covariates prepared on an aligned 1 km Mollweide grid:
night-time lights, annual mean temperature, annual precipitation, travel time to cities,
elevation, and slope.

Running the analysis
Run the scripts in the following order:
trajectory_descriptives.R
-> dml_main.R
-> dml_reliability.R
-> dml_summary.R
-> cpi_build.R
-> cpi_overlap.R
-> cpi_continent_summary.R
-> dml_robustness.R
-> figure scripts

