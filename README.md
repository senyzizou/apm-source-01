# Retail Alcohol Price Monitoring

## Research objective

This project collects online beverage offers to support reproducible research
on retail prices and product assortments.

## Methodology

The analytical population includes in-scope beverages with valid alcohol by
volume (ABV) of at least 0.5%. Price summaries apply additional eligibility
checks and report euros per litre and per 10 g of pure alcohol.

The primary analysis groups intermediate products by ABV below, exactly at,
or above 15%. The sensitivity analysis combines the first two groups into
ABV at or below 15% and retains a separate group above 15%. Both use the same
population and price eligibility rules.

## Implementation and reproducibility

The pipeline is implemented in R 4.6.0. Package versions are pinned in
[`renv.lock`](renv.lock). Versioned observations and analysis rules support
reproduction from archived source records.

## Offline tests

Run `Rscript --vanilla scripts/test.R` with the pinned packages installed.
The public suite uses synthetic inputs and simulated transport.

## Data availability

The public repository contains the analysis code and synthetic test inputs.
Original captures and research datasets are held in a restricted archive.
