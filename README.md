## Modules

| Menu | File | Contents |
|---|---|---|
| Learning Curve | `R/learning_curve.R` | Built-in sample data (30 units) or data upload (Excel / CSV); learning curve Y(u) = a u^(-b) with a and L estimated by log-log regression or entered manually; fit errors (MAD, MSE, MAPE) and forecasts for the next units |
| Forecasting | `R/forecasting.R` | Built-in sample data (48 months of sales) or data upload (Excel / CSV); Moving Average, Weighted MA, Simple Exponential Smoothing, Seasonal Factors (quick and dirty); Holt's method; Seasonal Decomposition, Winters' method; AR, MA, ARMA, ARIMA (Box-Jenkins) |
| Aggregate Planning | `R/aggregate_planning.R` | Data upload (Excel / CSV) with editable period names; K entered directly or computed from past data; Heuristic plans: zero-inventory (chase), constant workforce (level) and mixed; Linear programming with options for overtime, idle time and subcontracting; Transportation method (north-west corner, cheapest cell first, optimal); Disaggregation of the aggregate plan with the square-root rule |
| Facility Layout | `R/facility_layout.R` | From-to chart (trips x distance x cost per unit distance, row and column totals, largest cells highlighted); Assignment model solved with the Hungarian method (forbidden pairs, dummy machines, step-by-step tables, minimum total cost); Pairwise exchange (CRAFT idea): swaps the centroids of every pair of departments, applies the best swap and repeats until no improvement, with the cost of every candidate in every iteration |
| Facility Location | `R/facility_location.R` | Weighted factor rating (ranking of sites); Break-even analysis (total cost lines, crossover volumes, cheapest site for a given volume); Load-distance method (rectilinear or Euclidean distance) and centre of gravity; Single new facility: rectilinear minisum with the weighted median rule and Euclidean minisum with Weiszfeld iterations |
| Inventory Planning | `R/inventory_planning.R` | ABC analysis with editable limits and Pareto chart; EOQ and reorder point (also when the lead time is longer than the cycle); EPQ (production lot size); All-units quantity discount with any number of price ranges; Newsvendor model (discrete table or normal demand, starting inventory). Data upload (Excel / CSV) or manual input; the user chooses the time unit of demand and lead time (day / week / month / year) and the working days per year; order quantities and reorder points are rounded up |

Each forecasting page shows the forecasts, a plot and MAD, MSE and MAPE. Parameters can be entered manually or searched; Box-Jenkins pages also show ACF/PACF plots and parameter estimates.

Each aggregate planning page shows the plan table (workers, hired, fired, production, inventory, overtime, subcontracting), a plot of cumulative production against cumulative net demand, and a cost breakdown. When the number of workers is fractional, a second plan with workers rounded up is shown next to the original, with its cost.

The Facility Layout and Facility Location pages start with example data and accept pasted tables (comma, semicolon or tab separated, so they can be pasted straight from Excel). Layout and location results are shown as tables with the best cell or site highlighted, together with a plot.

Each inventory page shows a results table, a plot and a one-sentence policy summary (for example, "Order 200 units when the stock falls to 100 units"). The ABC results and the policy tables can be downloaded as Excel or CSV. Input checks give a clear warning for missing or negative values, for P <= demand in EPQ, and for price breaks that are not increasing.

Both the Learning Curve and the Forecasting modules open with built-in sample data, so results are shown without uploading a file. The Facility and Inventory modules also open with example data.

Packages: shiny, readxl, lpSolve, writexl.
