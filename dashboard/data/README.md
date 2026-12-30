# Dashboard Data

By Peter Thompson. These small tables feed the Power BI dashboard, Cost and Margin Watch. `R/15_dashboard_data.R` writes them.

| File | What It Holds |
|---|---|
| `prices.csv` | Monthly prices and price indexes behind the cost basket, from January 2009 |
| `basket.csv` | What each cost adds to the basket index each month, where the 2022 average is 100 |
| `margin.csv` | Hershey's quarterly revenue, gross profit, paper hedge loss, and gross margin. Dollar amounts are in millions |
| `past_margin_tests.csv` | Margin forecasts made from the ends of 2023, 2024, and 2025, with what happened |
| `past_price_tests.csv` | Price forecasts made every three months from December 2013, with what happened |

## Sources and Reuse

- **Cocoa and sugar prices:** World Bank Commodity Price Data (The Pink Sheet), licensed under [CC BY 4.0](https://creativecommons.org/licenses/by/4.0/). The World Bank lists the International Cocoa Organization as the source for cocoa. Changes made: two series were picked out, reshaped, and combined with other data. The World Bank did not review or approve this work.
- **Dairy, corn sweetener, packaging, and freight price indexes:** U.S. Bureau of Labor Statistics, Producer Price Index, accessed December 30, 2026. Recent months can be revised. BLS.gov cannot vouch for the data or analyses derived from these data after retrieval from BLS.gov.
- **Revenue, gross profit, and hedge amounts:** The Hershey Company's filings and earnings releases on SEC EDGAR. Hershey did not review or take part in this work.

The basket weights are examples. They are not Hershey's recipe or costs. This is not investment advice.
