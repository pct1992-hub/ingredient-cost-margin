# Ingredient Cost and Margin Forecast

**[Open the Ingredient Margin Planner](https://01a2c71b-1f55-abdd-767d-2c3ecf01415b.share.connect.posit.cloud/)** to build your own product, change the assumptions, and see the effect on gross margin. No sign-in is needed. If nobody has used it for a while, it may need a moment to start.

**[Read the Report](https://pct1992-hub.github.io/ingredient-cost-margin/report/cost_and_margin_report.html)** for the findings, the 2027 forecast, and what to build into a budget. Short on time? Read the **[One-Page Summary (PDF)](report/one_page_summary.pdf)**.

By Peter Thompson. How long does an ingredient price jump take to reach gross margin, and what range of costs should a budget plan for? This project uses public price data and The Hershey Company's public filings as the test case.

The report, the one-page summary, the first forecast, the live app, and the Power BI dashboard are all ready to use.

## The Report: Cocoa Doubled. When Did It Hit the Margin?

Cocoa's price jump reached Hershey's margin in line with a delay of about one to four quarters, and paper gains on hedges hid the start of it. Read it as a [web page](https://pct1992-hub.github.io/ingredient-cost-margin/report/cost_and_margin_report.html) or a [nine-page PDF](report/cost_and_margin_report.pdf). The [one-page summary](report/one_page_summary.pdf) is written for a CFO: the cost range to budget for, the margin at risk, and the options.

## The Forecast

The [forecast dated December 30, 2026](forecasts/2026-12-30/README.md) covers the fourth quarter of 2026 and all of 2027. It is never edited after publishing, and it will be scored as Hershey reports results.

## The App: Ingredient Margin Planner

The [live app](https://01a2c71b-1f55-abdd-767d-2c3ecf01415b.share.connect.posit.cloud/) lets you build your own product, change the assumptions, and see the effect on gross margin. The products in it are examples, not real products. It reads one saved file and never calls an outside source. Its code is in `app/`. To run it on your own computer, use `shiny::runApp("app")`.

## The Dashboard: Cost and Margin Watch

The [Power BI dashboard](dashboard/README.md) tracks costs, margin, and forecast against actual. [Download it](https://github.com/pct1992-hub/ingredient-cost-margin/raw/main/dashboard/cost_margin_watch.pbix) and open it in the free Power BI Desktop for Windows. The data is saved inside, so no script is needed. Without Power BI, you can see [pictures of all four pages](dashboard/README.md#the-pages).

## How to Rebuild the Data

The original downloads are not stored here. The small cleaned tables behind the dashboard are in `dashboard/data/`. To rebuild everything, run these from the project folder, in order:

1. `R/01_download_worldbank.R` saves the World Bank monthly prices and latest forecasts.
2. `R/02_download_ppi.R` saves the producer price indexes from the US Bureau of Labor Statistics.
3. `R/03_download_sec.R`, `R/03b_download_sec_segments.R`, `R/03c_download_sec_releases.R`, and `R/03d_download_sec_reports.R` save Hershey's SEC filings. The SEC asks for a name and email. Put `SEC_CONTACT_NAME` and `SEC_CONTACT_EMAIL` in a file called `.Renviron`, which Git ignores.
4. `R/04_clean_prices.R`, `R/05_parse_releases.R`, `R/06_build_margin.R`, and `R/07_price_and_margin_chart.R` build the tables and the figure.
5. `R/05b_parse_price_volume.R`, `R/08_price_backtest.R`, `R/10_lag_model.R`, `R/11_margin_forecast.R`, `R/12_decisions.R`, and `R/13_model_charts.R` run the models. `R/model_helpers.R` and `R/09_basket.R` hold shared pieces.
6. `R/14_app_data.R` saves the prices and ranges the app needs.
7. `R/15_dashboard_data.R` writes the small tables the dashboard reads. Push them to GitHub so that Refresh picks them up.
8. `quarto render report/cost_and_margin_report.qmd` builds both versions of the report, and `quarto render report/one_page_summary.qmd` builds the summary. They need [Quarto](https://quarto.org/) and the Segoe UI font. The charts are in `report/charts.R`.
9. `tests/test_load.R`, `tests/test_models.R`, and `tests/test_app.R` check the results.

Each download goes into a dated folder under `data/raw/` and is never overwritten.

## Notes

Sources: World Bank Commodity Price Data (CC BY 4.0), US Bureau of Labor Statistics (accessed December 30, 2026), and Hershey's SEC filings. BLS.gov cannot vouch for the data or analyses derived from these data after retrieval from BLS.gov.

This is an independent analysis of public filings. Hershey did not review it or take part in it. It is not investment advice.
