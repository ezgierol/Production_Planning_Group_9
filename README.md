# Production Planning – Group 9

Shiny application for the Production Planning course (Nahmias, *Production and Operations Analysis*).

https://connect.posit.cloud/ezgierol/content/01a27fbb-d125-433d-8c5d-927336e5f5eb

## How it works

The app opens empty. Every page has its own data: upload an Excel (.xlsx/.xls) or CSV file
or type the values into the tables, then enter the costs and parameters.
Pages do not depend on data entered on another page.
Empty cells are never counted as 0; the app names the empty cells and asks you to fill them in.
Date columns in Excel files are read as text and can be used as period names; period names can be edited.

## Menu

| Menu | Pages (drop-down) | Files in `R/` |
|---|---|---|
| Strategy | Learning curve, Capacity planning (make or buy) | `learning_curve.R`, `capacity_planning.R` |
| Forecasting | Moving average, Weighted moving average, Exponential smoothing, Seasonal factors, Holt's method, Seasonal decomposition, Winters' method, Box-Jenkins (AR, MA, ARMA, ARIMA), Compare methods | `moving_average.R`, `weighted_moving_average.R`, `exponential_smoothing.R`, `seasonal_factors.R`, `holt.R`, `seasonal_decomposition.R`, `winters.R`, `box_jenkins.R`, `compare_methods.R` |
| Aggregate Planning | Heuristic plans, Linear programming, Transportation method, Disaggregation | `heuristic_plans.R`, `linear_programming.R`, `transportation.R`, `disaggregation.R` |
| Facility Layout | From-to chart, Assignment model, Pairwise exchange (CRAFT), Rank order clustering | `from_to_chart.R`, `assignment_model.R`, `pairwise_exchange.R`, `rank_order_clustering.R` |
| Facility Location | Weighted factor rating, Break-even, Load-distance & centre of gravity, Single new facility, Minimax | `factor_rating.R`, `break_even.R`, `load_distance.R`, `single_facility.R`, `minimax.R` |
| Inventory Planning | ABC analysis, EOQ and reorder point, EPQ, Quantity discount, Newsvendor | `abc_analysis.R`, `eoq.R`, `epq.R`, `quantity_discount.R`, `newsvendor.R` |

`R/helpers.R` holds the common building blocks (file upload, editable tables, data checks, the data
input of the forecasting and aggregate planning pages, error measures, plots) and `R/home.R` the home page.

Notes on the methods:
- Box-Jenkins: parameters are estimated by least squares (`arima(..., method = "CSS")`); the search tries p and q from 0 to 2 for the d chosen by the user and picks the lowest MSE, with all models compared on the same periods.
- Moving average searches try N up to n/2, all compared on the same periods.
- Linear programming: options for overtime, idle time and subcontracting; fractional workers are rounded up and shown next to the LP plan.
- Transportation method: no plan is shown when the cumulative capacity cannot cover the cumulative demand (back orders are not allowed); workers = regular production / (K x working days), starting from W0.

## Repository structure

```
app.R            main menu
manifest.json    package list for Posit Connect Cloud
README.md        group information
R/               one file per topic
```

Packages: shiny, bslib, DT, readxl, writexl, lpSolve.
After changing files or adding a package, refresh the manifest: `rsconnect::writeManifest(dirname(file.choose()))`.
