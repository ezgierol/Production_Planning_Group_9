# Production Planning – Group 9

Shiny application for the Production Planning course (Nahmias, *Production and Operations Analysis*).

**Live app:** _add the Connect Cloud link here_

## Group members

| Name | GitHub user name | Topics |
|---|---|---|
| | ezgierol | |
| | | |
| | | |
| | | |

## Menu

| Menu | Pages (drop-down) | Files in `R/` |
|---|---|---|
| Strategy | Learning curve, Capacity planning | `learning_curve.R`, `capacity_planning.R` |
| Forecasting | Data, Moving average, Weighted moving average, Exponential smoothing, Holt's method, Compare methods | `forecast_data.R`, `moving_average.R`, `weighted_moving_average.R`, `exponential_smoothing.R`, `holt.R`, `compare_methods.R` |
| Time Series | Seasonal factors, Seasonal decomposition, Winters' method, Box-Jenkins, Forecast monitoring | `seasonal_factors.R`, `seasonal_decomposition.R`, `winters.R`, `box_jenkins.R`, `forecast_monitoring.R` |
| Aggregate Planning | Data, Heuristic plans, Linear programming, Transportation method, Disaggregation | `aggregate_data.R`, `heuristic_plans.R`, `linear_programming.R`, `transportation.R`, `disaggregation.R` |
| Facility Layout | From-to chart, Assignment model, Pairwise exchange (CRAFT), Rank order clustering | `from_to_chart.R`, `assignment_model.R`, `pairwise_exchange.R`, `rank_order_clustering.R` |
| Facility Location | Weighted factor rating, Break-even, Load-distance & centre of gravity, Single new facility, Minimax | `factor_rating.R`, `break_even.R`, `load_distance.R`, `single_facility.R`, `minimax.R` |
| Inventory Planning | ABC analysis, EOQ and reorder point, EPQ, Quantity discount, Newsvendor | `abc_analysis.R`, `eoq.R`, `epq.R`, `quantity_discount.R`, `newsvendor.R` |

`R/helpers.R` holds the common building blocks (file upload, error measures, editable tables, plots) and `R/home.R` the home page.

## Repository structure

```
app.R            main menu
manifest.json    package list for Posit Connect Cloud
README.md        group information
R/               one file per topic
```

Packages: shiny, bslib, DT, readxl, writexl, lpSolve.
After adding a package, refresh the manifest: `rsconnect::writeManifest(dirname(file.choose()))`.
