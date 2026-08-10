# Volatility-Managed Multifactor Portfolios

Official repository of the WU Master's thesis of Tomáš Šamaj (MSc in Quantitative
Finance). The thesis compares two volatility-management designs, own-volatility
factor timing and a conditional mean-variance optimiser, on a single-stock
platform, and studies their real-world implementability under transaction and
shorting costs.

## Repository structure

```
VMP.R                R code for the full empirical analysis (Parts 1, 1b, 3, 4).
nber_data_raw.RData  NBER recession indicator used in the Part 1 figures.
README.md            This file.
```

## Running the code

Open `VMP.R` in an IDE with R installed and run it. The script sets its working
directory to its own location, so keep `nber_data_raw.RData` in the same folder.
The standard published factor data (Fama-French, q5, AQR BAB) is downloaded
automatically from the web on the first run and cached locally.

## Single-stock data (not included)

Parts 3 and 4 rebuild the nine factors from individual stocks and read two large
files:

```
data/processed/thesis_factor_weights.parquet
data/processed/return_data/return_data/world_ret_monthly.parquet
```

These are derived from CRSP/Compustat through WRDS and are **not** included here,
as the underlying data is subject to the WRDS licence. They can be regenerated
with the factor-replication code in the forked repository below.

## Factor replication (forked repository)

The single-stock factor weights and returns are produced with a modified fork of
the JKP data library:

**https://github.com/tomassamaj/jkp-data**

This fork adapts the characteristic-based factor construction of Jensen, Kelly and
Pedersen (2023) to the nine factors and conventions used in the thesis (for
example the 3/6-month accounting publication lags and the factor definitions
described in the Data chapter). Running that code against a WRDS subscription
regenerates the two parquet files above.
