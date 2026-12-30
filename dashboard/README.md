# Cost and Margin Watch

By Peter Thompson. This Power BI dashboard tracks a cost basket, Hershey's gross margin, and how the [forecast dated December 30, 2026](../forecasts/2026-12-30/README.md) compares with actual results.

## How to Open It

1. Install the free [Power BI Desktop](https://www.microsoft.com/power-platform/products/power-bi/desktop). It runs on Windows only.
2. [Download the dashboard](https://github.com/pct1992-hub/ingredient-cost-margin/raw/main/dashboard/cost_margin_watch.pbix) and open it. The data is saved inside, so no script is needed.
3. To get newer numbers, press Refresh. If Power BI asks how to connect, choose Anonymous, then Connect. No sign-in is needed.

Refresh reads the small tables in [`data`](data/README.md) and the dated forecast from this repository. New numbers appear only after those tables are updated here.

To test your own product, use the [Ingredient Margin Planner](https://01a2c71b-1f55-abdd-767d-2c3ecf01415b.share.connect.posit.cloud/). If nobody has used it for a while, it may need a moment to start.

## The Pages

### Cost Basket

![Cost basket index by month, what each cost added, and the latest prices](pictures/1_cost_basket.jpg)

### Cost and Margin

The slider shifts costs forward zero to eight quarters. The best estimate of the delay is about one to four quarters. That rests mostly on one event, the 2024 cocoa price jump.

![Cost basket and gross margin changes, with a slider that shifts costs forward](pictures/2_cost_and_margin.jpg)

### Forecast and Actual

![The dated forecast, its range, the scorecard, and past tests](pictures/3_forecast_and_actual.jpg)

### Method and Limits

![How the numbers are made and what they cannot tell you](pictures/4_method_and_limits.jpg)

## Notes

The basket weights are examples. They are not Hershey's recipe or costs. Hershey did not review this work or take part in it. This is not investment advice.
