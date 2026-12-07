# The Laki eruption of 1783–1784
Matthias Herbst & Dominik Häfliger — Climatology III, University of Bern, 2026.

## Research question
How can volcanic radiative forcing and atmospheric circulation help explain contrasting regional and hemispheric temperature anomalies following Laki?

## Reproduce
Run from the repository root. Obtain inputs as described in `data/README.md`.
In R: `install.packages(c("ncdf4","maps"))`, then `source("scripts/analysis.R")`.
Alternatively run `Rscript scripts/analysis.R`. Outputs go to `results/`.
For a fresh rendering of the time series: `python -m pip install -r requirements.txt`, then `python scripts/plot_time_series.py`.
The Python script recreates the scientific content, not pixel-identical poster artwork; exact embedded poster images are archived in `figures/`. The four annual AOD values used by Python are a derived subset of the course predictor file.

## Methods
Monthly ModE-RA ensemble means; seasonal anomalies relative to 1753–1782, equal month weights. DJF is assigned to January/February year. Maps cover 80°W–50°E, 25–80°N. Central Europe: 5–20°E, 45–55°N; Northern Hemisphere: 0–90°N. Regional means use cosine latitude weights. SLP converted to hPa, precipitation to mm/day. Sample standard deviation and ranks compare each event to the preceding 20, 30 or 50 reference seasons. ±2 SD is descriptive, not a significance test.

## Results
Central Europe: JJA 1783 +0.56 °C; DJF 1783/84 −3.39 °C (−2.69 reference SD, coldest of 31); JJA 1784 −0.29 °C. Winter anomaly ranges from −3.37 to −3.45 °C across reference periods. Ensemble means cannot isolate causal effects or quantify ensemble spread.

## Contents
- `scripts/`: R analysis and Python time-series rendering.
- `results/`: original R outputs (PNG/PDF/CSV) and four annual AOD values.
- `figures/`: archived poster artwork.
- `REFERENCES.md`: literature and DOI links.
- `data/README.md`: input instructions.

## Provenance and limitations
ModE-RA: Valler et al. (2024), DOI 10.1038/s41597-023-02733-8. AOD: Climatology III course predictor dataset; original reconstruction not identified. No raw NetCDF files are distributed. Confirm redistribution permission for derived outputs and course AOD values before making public. The R analysis was run by the authors previously; the packaged R script has only a changed default output directory. No license is asserted for third-party data.
