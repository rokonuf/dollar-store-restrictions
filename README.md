# The Impact of Dollar Store Restrictions on Food-at-Home Retail

Replication code for Roknuzzaman, M. and Mullally, C. "The Impact of Dollar Store
Restrictions on Food-at-Home Retail." Under review at *Food Policy*.

## Overview
About 62 U.S. cities adopted zoning rules that restrict dollar stores at different times.
This project estimates how these restrictions changed food-at-home retail using
generalized synthetic control on a city-by-year panel for 2012 to 2023.

## Data
- **USDA SNAP Retailer Historical Data** (public): store locations and types, 2012 to 2023.
  Available from the USDA Food and Nutrition Service.
- **Dollar store zoning restrictions** (hand-collected from city ordinances):
  available from the author on request.

Raw data are not included in this repository.

## Code
All analysis is in `dollar_store_restrictions_analysis.R`, organized into six sections:

1. Load packages and set up
2. Clean USDA retailer data
3. Build the city-by-year panel and merge policy dates
4. Main generalized synthetic control estimates
5. Robustness and placebo tests
6. Figures and tables

## Software
R (version X.X) with packages: `gsynth`, `fixest`, `data.table`, `ggplot2`.

## Contact
Md Roknuzzaman · md.roknuzzaman@ufl.edu · www.mdroknuzzaman.com
