# Airbnb Pricing Analysis: Hedonic Regression

What drives Airbnb nightly prices in Geneva, Zurich and Rotterdam? A hedonic regression model in R, built to give property managers evidence-based pricing advice.

![Average price by number of amenities](images/amenities_vs_price.png)

## Results at a glance

| Measure | Result |
|---|---|
| Listings analysed | 5,430 after cleaning (from 7,487) |
| Final model fit | Adjusted R² 0.397 (training), R² 0.302 (test) |
| Test error | RMSE $86.70, MAE $50.35 per night |
| Biggest price driver | Entire homes priced 183% above shared rooms |
| Cheapest win for hosts | Listings with 50+ amenities average $202 a night vs $139 for 1 to 10 |

## Business problem

A property management company wants to know which property, host and location features significantly change nightly prices, so it can advise hosts on pricing and listing strategy.

## Data

[Inside Airbnb](https://insideairbnb.com/) listings (March 2026) for Geneva (2,719), Zurich (3,417) and Rotterdam (1,351). The data is not included in this repository; see [`data/README.md`](data/README.md).

## Approach

- **Cleaning:** parsed prices, fixed boolean columns, rebuilt bathroom counts from text (26% missing), and removed zero prices and the top 1% of outliers.
- **Missing review scores (21.5%):** median imputation with a `has_reviews` flag, so new listings are kept rather than dropped.
- **Feature engineering:** distance to city centre (Haversine formula), amenity counts parsed from JSON, host experience in years, and log-transformed price.
- **Hypotheses:** five tested with ANOVA, Welch t-tests and correlations (room type, guest capacity, Superhost status, review score, city).
- **Modelling:** three nested linear regression models on an identical sample, compared with AIC and BIC, evaluated on an 80/20 train-test split, with Duan smearing for back-transformation.
- **Diagnostics:** residual plots, Q-Q plot, VIF (all GVIF below 1.6), Durbin-Watson (1.985) and Cook's distance.

## Key findings

![Actual vs predicted prices](images/actual_vs_predicted.png)

- **Room type** has the largest effect: entire homes price 183% above shared rooms, and private rooms 65% above.
- **Each extra guest** of capacity adds about 9.5% to the nightly price, consistently across all three cities.
- **Location matters:** each kilometre from the city centre reduces price by about 2.9%.
- **Superhost status has no significant price effect** (p = 0.574). Reputation seems to drive bookings rather than higher prices.
- **Amenities are the low-cost win:** listing more amenities is linked to a 45% higher average price, with no physical investment needed.

## Tools

R · tidyverse · car · lmtest · Metrics · jsonlite · corrplot · ggplot2 · patchwork

## Repository structure

```
├── R/airbnb_hedonic_pricing.R   # cleaning, EDA, hypothesis tests, 3 models, diagnostics
├── data/README.md               # how to obtain the data
├── report/                      # full written report (PDF)
└── images/                      # figures used in this README
```

## How to run

1. Place the combined listings file in `data/` (see [`data/README.md`](data/README.md)).
2. Install the packages listed at the top of the script.
3. Run `R/airbnb_hedonic_pricing.R` from the repository root.

## Report

The full report, including the literature review, hypothesis results and model diagnostics, is in [`report/`](report/Airbnb_Hedonic_Pricing_Report.pdf).

---

MSc Business Analytics coursework, Statistics for Business Analytics module, Queen's University Belfast (2026). By [Harsh Vikram Singh](https://www.linkedin.com/in/harsh-vikram-singh-20b455241/).
