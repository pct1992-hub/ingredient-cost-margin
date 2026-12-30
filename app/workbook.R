# Build the Excel download. Totals are live formulas, so changing an input on the Inputs sheet updates the results.
plan_workbook <- function(p, D, product, case) {
  library(openxlsx)
  wb <- createWorkbook(creator = "Peter Thompson", title = "Ingredient Margin Planner"); modifyBaseFont(wb, fontSize = 11, fontName = "Calibri")
  for (s in c("Summary", "Inputs", "Monthly Plan", "Notes")) addWorksheet(wb, s, gridLines = FALSE)
  title <- createStyle(fontSize = 16, textDecoration = "bold"); head <- createStyle(textDecoration = "bold", border = "bottom", wrapText = TRUE, valign = "bottom")
  entry <- createStyle(fontColour = "#1F5FBF"); pct <- createStyle(numFmt = "0.0%"); money <- createStyle(numFmt = "$#,##0.00"); num <- createStyle(numFmt = "0.000"); wrap <- createStyle(wrapText = TRUE, valign = "top")
  put <- \(s, v, r, c = 1) writeData(wb, s, v, startRow = r, startCol = c, colNames = FALSE)
  style <- \(s, st, r, c) addStyle(wb, s, st, rows = r, cols = c, gridExpand = TRUE, stack = TRUE)
  calc <- \(s, f, r, c) writeFormula(wb, s, f, startRow = r, startCol = c)
  months <- seq(D$last_month, by = "month", length.out = 13)[-1]

  put("Inputs", "Inputs", 1); style("Inputs", title, 1, 1); put("Inputs", "Blue cells can be changed. The totals on the other sheets update.", 2)
  put("Inputs", data.frame("Input", "Value"), 4); style("Inputs", head, 4, 1:2)
  put("Inputs", data.frame(c("Selling Price per Unit", "Cost per Unit", "Price Increase", "Month the Changes Start (1 to 12)", "Volume Lost for Each 1% of Price Increase", "Cut in Pack Size", "Target Gross Margin"),
    c(p$price, p$cost, p$raise / 100, p$start, p$loss / 100, p$pack / 100, p$target / 100)), 5)
  style("Inputs", entry, 5:11, 2); style("Inputs", money, 5:6, 2); style("Inputs", pct, c(7, 9:11), 2)
  put("Inputs", data.frame("Cost Item", "Share of Cost", "Price Change Used"), 14); style("Inputs", head, 14, 1:3)
  put("Inputs", data.frame(unname(item_names), unname(p$share[names(item_names)]) / 100, c(unname(p$change[items]) / 100, NA)), 15); style("Inputs", entry, 15:22, 2); style("Inputs", pct, 15:23, 2:3)
  put("Inputs", "Total (Must Be 100%)", 23); calc("Inputs", "SUM(B15:B22)", 23, 2); style("Inputs", createStyle(textDecoration = "bold", border = "top"), 23, 1:3)
  put("Inputs", "The price changes, hedge, and delay were worked out in the app. Changing them here has no effect. Change them in the app and download again.", 25)

  h <- c("Month Number", "Month", paste(item_names[items], "Cost Index"), "Unit Cost", "Selling Price", "Units (100 = Today)", "Sales", "Total Cost", "Gross Profit", "Gross Margin")
  put("Monthly Plan", "Monthly Plan", 1); style("Monthly Plan", title, 1, 1); put("Monthly Plan", "A cost index of 1.10 means that item costs 10% more than today. Middle case only.", 2)
  put("Monthly Plan", as.data.frame(t(h)), 4); style("Monthly Plan", head, 4, seq_along(h))
  index <- vapply(items, \(k) item_cost(p, D, k)[1, ], numeric(13)); r <- 5:17
  put("Monthly Plan", data.frame(c(1:12, "Full"), c(format(months, "%b %Y"), "Full Effect")), 5); writeData(wb, "Monthly Plan", 1:12, startRow = 5, startCol = 1, colNames = FALSE)
  put("Monthly Plan", as.data.frame(index), 5, 3); style("Monthly Plan", num, r, 3:9)
  on <- sprintf(ifelse(r == 17, "TRUE", "A%d>=Inputs!$B$8"), r); on <- ifelse(r == 17, "TRUE", sprintf("A%d>=Inputs!$B$8", r))
  calc("Monthly Plan", sprintf("Inputs!$B$6*((C%1$d*Inputs!$B$15+D%1$d*Inputs!$B$16+E%1$d*Inputs!$B$17+F%1$d*Inputs!$B$18+G%1$d*Inputs!$B$19)*IF(%2$s,1-Inputs!$B$10,1)+H%1$d*Inputs!$B$20+I%1$d*Inputs!$B$21+Inputs!$B$22)", r, on), 5, 10)
  calc("Monthly Plan", sprintf("Inputs!$B$5*IF(%s,1+Inputs!$B$7,1)", on), 5, 11)
  calc("Monthly Plan", sprintf("100*IF(%s,MAX(0,1-Inputs!$B$9*Inputs!$B$7*100),1)", on), 5, 12)
  calc("Monthly Plan", sprintf("K%1$d*L%1$d", r), 5, 13); calc("Monthly Plan", sprintf("J%1$d*L%1$d", r), 5, 14); calc("Monthly Plan", sprintf("M%1$d-N%1$d", r), 5, 15); calc("Monthly Plan", sprintf("O%1$d/M%1$d", r), 5, 16)
  put("Monthly Plan", "12-Month Total", 18, 2); for (j in 12:15) calc("Monthly Plan", sprintf("SUM(%1$s5:%1$s16)", LETTERS[j]), 18, j); calc("Monthly Plan", "O18/M18", 18, 16)
  style("Monthly Plan", createStyle(textDecoration = "bold", border = "top"), 18, 1:16); style("Monthly Plan", createStyle(numFmt = "$#,##0.000"), r, 10:11); style("Monthly Plan", createStyle(numFmt = "#,##0.0"), 5:18, 12); style("Monthly Plan", money, 5:18, 13:15); style("Monthly Plan", pct, 5:18, 16)
  freezePane(wb, "Monthly Plan", firstActiveRow = 5, firstActiveCol = 3)

  put("Summary", "Ingredient Margin Planner", 1); style("Summary", title, 1, 1); put("Summary", "By Peter Thompson. Uses your assumptions and an example product. It is not a forecast and not investment advice.", 2)
  put("Summary", data.frame("Product", product), 4); put("Summary", data.frame("Case", case), 5); put("Summary", data.frame("Price Data Through", format(D$last_month, "%B %Y")), 6)
  put("Summary", data.frame("Result", "Value"), 8); style("Summary", head, 8, 1:2)
  rows <- list(c("Gross Margin Today", "1-Inputs!B6/Inputs!B5"), c("Gross Margin, Next 12 Months", "'Monthly Plan'!P18"), c("Gross Margin, Full Effect", "'Monthly Plan'!P17"), c("Target Gross Margin", "Inputs!B11"),
    c("Next 12 Months Compared with Target", "B10-B12"), c("Sales, Next 12 Months (100 Units a Month Today)", "'Monthly Plan'!M18"), c("Total Cost, Next 12 Months", "'Monthly Plan'!N18"), c("Gross Profit, Next 12 Months", "'Monthly Plan'!O18"),
    c("Cost Shares Add to 100%", "IF(ABS(Inputs!B23-1)<0.0005,\"Yes\",\"No: fix the shares on the Inputs sheet\")"))
  for (i in seq_along(rows)) { put("Summary", rows[[i]][1], 8 + i); calc("Summary", rows[[i]][2], 8 + i, 2) }
  style("Summary", pct, 9:13, 2); style("Summary", money, 14:16, 2); style("Summary", createStyle(halign = "right"), 17, 2)
  put("Summary", "If the values look empty, select Enable Editing in Excel.", 19)

  notes <- c(sprintf("Prices: World Bank and US Bureau of Labor Statistics data through %s.", format(D$last_month, "%B %Y")),
    sprintf("Delay: costs follow the average price from %d to %d months earlier. The app starts at 3 to 12 months, an estimate from Hershey's public filings.", p$delay[1], p$delay[2]),
    if (p$recent) "Recent price changes that have not reached cost yet are included." else "Recent price changes that have not reached cost yet are left out.",
    sprintf("Hedge: %s%% of the next year's %s is locked in at %s%% compared with today's price.", format(p$hedge), tolower(item_names[[p$hedge_item]]), format(p$lock)),
    "Full effect: month 12 prices once they have worked all the way into cost.",
    "Labor and other costs are held at today's level. All costs are treated as costs per unit.",
    "This workbook shows the middle case. The range and the chance of missing the target are in the app.",
    "BLS.gov cannot vouch for the data or analyses derived from these data after retrieval from BLS.gov.",
    "Hershey did not review this or take part in it. It is not investment advice.")
  put("Notes", "Notes", 1); style("Notes", title, 1, 1); put("Notes", data.frame(notes), 3); style("Notes", wrap, 3:(2 + length(notes)), 1)
  setColWidths(wb, "Summary", 1:2, c(48, 34)); setColWidths(wb, "Inputs", 1:3, c(44, 16, 20)); setColWidths(wb, "Monthly Plan", 1:16, c(9, 13, rep(12, 14))); setColWidths(wb, "Notes", 1, 100)
  wb
}
