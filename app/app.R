# Ingredient Margin Planner, by Peter Thompson.
# Everything loads from one saved file. The app never calls the World Bank, the BLS, or the SEC.
library(shiny); library(bslib); library(ggplot2)
source("planner.R", local = TRUE); source("workbook.R", local = TRUE)
D <- readRDS("data/planner_data.rds")
months <- seq(D$last_month, by = "month", length.out = 13)[-1]
data_month <- format(D$last_month, "%B %Y")
ink <- "#191919"; soft <- "#666666"; blue <- "#257de0"; orange <- "#f47230"; grey <- "#b4b4b4"
pc <- \(x, d = 1) paste0(formatC(x + 0, format = "f", digits = d), "%")
signed <- \(x, d = 1) { r <- round(x, d) + 0; paste0(ifelse(r > 0, "+", ""), formatC(r, format = "f", digits = d)) }
own_case <- "Your Own Changes"

# Every input gets a title and one plain sentence.
ask <- \(input, help) div(class = "ask", input, div(class = "help", help))
number <- \(id, label, value, help, ...) ask(numericInput(id, label, value, width = "100%", ...), help)
small <- \(prefix, k, value, ...) numericInput(paste0(prefix, k), item_names[[k]], value, width = "100%", ...)
bar <- products[["Chocolate Bar"]]

side <- sidebar(id = "inputs", width = 370, open = list(desktop = "open", mobile = "closed"), title = "Your Product and Assumptions",
  actionButton("reset", "Reset Everything", class = "btn-outline-secondary btn-sm"),
  accordion(open = c("Product", "Ingredient Prices"), multiple = TRUE,
    accordion_panel("Product",
      ask(selectInput("product", "Start From", names(products), width = "100%"), "Pick an example or start blank. The numbers are examples, not a real product."),
      number("price", "Selling Price per Unit ($)", bar$price, "What you charge the buyer for one unit.", min = 0, step = 0.05),
      number("cost", "Cost per Unit ($)", bar$cost, "What one unit costs you to make and ship today.", min = 0, step = 0.05),
      div(class = "group", "Share of Cost (%)"), div(class = "help", "How much of the cost per unit goes to each item. The shares must add up to 100%."),
      div(class = "grid", lapply(names(item_names), \(k) small("share_", k, bar$share[[k]], min = 0, max = 100, step = 1))), uiOutput("share_total")),
    accordion_panel("Ingredient Prices",
      ask(selectInput("case", "Ready-Made Case", c(names(D$cases), own_case), width = "100%"), textOutput("case_note", inline = TRUE)),
      div(class = "group", "Price Change from Today (%)"), div(class = "help", sprintf("How far each price moves from its %s level, starting next month. The forecast is no change.", data_month)),
      div(class = "grid", lapply(items, \(k) small("change_", k, 0, step = 5)))),
    accordion_panel("Timing",
      ask(sliderInput("delay", "Months Until a Price Change Reaches Cost", 0, 18, defaults$delay, step = 1, width = "100%"), "Cost catches up evenly between these two months. The starting values are an estimate from Hershey's public filings: about one to four quarters."),
      ask(checkboxInput("recent", "Include Recent Price Changes Still on the Way", defaults$recent, width = "100%"), "Counts price moves from the past year that the delay says haven't reached your cost yet. Turn it off if your cost is already up to date.")),
    accordion_panel("Hedging",
      ask(selectInput("hedge_item", "Item to Lock In", setNames(items, item_names[items]), bar$hedge, width = "100%"), "The item you buy ahead or fix the price of."),
      ask(sliderInput("hedge", "Share of Next Year's Need Locked In (%)", 0, 100, defaults$hedge, step = 5, width = "100%"), "How much of the next 12 months of buying already has a fixed price."),
      number("lock", "Locked Price Compared with Today (%)", defaults$lock, "Use 0 for today's price, 10 for 10% above it, or -10 for 10% below it.", step = 1)),
    accordion_panel("Your Response",
      number("raise", "Price Increase (%)", defaults$raise, "How much you raise the selling price.", min = 0, max = 100, step = 1),
      number("loss", "Volume Lost for Each 1% of Price Increase (%)", defaults$loss, "The share of unit sales you expect to lose. The 1% starting value is an example.", min = 0, max = 10, step = 0.1),
      number("pack", "Cut in Pack Size (%)", defaults$pack, "How much less of each ingredient goes into a unit sold at the same price.", min = 0, max = 50, step = 1),
      ask(selectInput("start", "Month the Changes Start", setNames(1:12, format(months, "%B %Y")), defaults$start, width = "100%"), "When the price increase and the smaller pack begin.")),
    accordion_panel("Goal", number("target", "Target Gross Margin (%)", NA, "The margin you want to reach. Leave it blank to use today's margin.", step = 0.5))))

result <- \(title, ..., tag) card(full_screen = TRUE, card_header(div(class = "head", span(title), uiOutput(tag, inline = TRUE))), ...)
hover_plot <- \(id, height) div(class = "plot", plotOutput(id, height = height, hover = hoverOpts(paste0(id, "_at"), delay = 60, delayType = "throttle", nullOutside = TRUE)), uiOutput(paste0(id, "_tip")))

ui <- page_sidebar(
  title = "Ingredient Margin Planner", window_title = "Ingredient Margin Planner", lang = "en", fillable = FALSE, sidebar = side,
  theme = bs_theme(version = 5, primary = blue, base_font = "system-ui, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif", "border-radius" = "6px"),
  tags$head(tags$meta(name = "author", content = "Peter Thompson"), tags$meta(name = "description", content = "See how ingredient prices, hedging, and price increases could change a product's gross margin."),
    tags$style(HTML("
    .help{font-size:.82rem;color:#5c5c5c;line-height:1.35}.ask{margin-bottom:1rem}.ask .form-group,.grid .form-group{margin-bottom:.25rem}
    .group{font-weight:500;margin-top:.5rem}.grid{display:grid;grid-template-columns:1fr 1fr;gap:.35rem .75rem;margin:.5rem 0}.grid label{font-size:.85rem;margin-bottom:.1rem}
    .head{display:flex;justify-content:space-between;align-items:center;gap:.75rem;flex-wrap:wrap}.badge-own,.badge-fc{font-size:.74rem;font-weight:500;border-radius:4px;padding:.15rem .5rem}
    .badge-own{background:#fdeadf;color:#7a3208}.badge-fc{background:#e3effc;color:#174f91}
    .stats{display:grid;grid-template-columns:repeat(auto-fit,minmax(205px,1fr));gap:1rem;margin-bottom:1rem}.stat{border:1px solid #dedede;border-radius:6px;padding:.9rem 1rem}
    .stat .name{font-size:.88rem;color:#444}.stat .big{font-size:1.9rem;font-weight:600;line-height:1.25}.stat .more{font-size:.84rem;color:#5c5c5c}
    .plot{position:relative}.tip{position:absolute;pointer-events:none;background:#fff;border:1px solid #bbb;border-radius:4px;padding:.35rem .55rem;font-size:.82rem;z-index:20;max-width:230px}
    .notice{border:1px solid #e8b48f;background:#fff6f0;border-radius:6px;padding:.9rem 1rem;margin:.75rem 0}.foot{font-size:.82rem;color:#5c5c5c;border-top:1px solid #dedede;margin-top:1.25rem;padding-top:.75rem}
    .phone-only{display:none}@media(max-width:575.98px){.phone-only{display:inline-block}.stats{grid-template-columns:1fr 1fr!important;gap:.6rem!important}.stat{padding:.65rem .75rem!important}.stat .big{font-size:1.45rem!important}}
    .answer{font-size:1.05rem;margin:.25rem 0 1rem;max-width:68ch}.doc{max-width:72ch}.ok{color:#23652f;font-size:.85rem}.bad{color:#9c2f06;font-size:.85rem;font-weight:500}
    details summary{cursor:pointer;font-size:.88rem;color:#174f91}table{font-size:.88rem}.card-header{font-weight:600}.bslib-grid{margin-bottom:1rem}.controls{display:flex;gap:1.5rem;flex-wrap:wrap;align-items:flex-end;justify-content:space-between}"))),
  navset_underline(
    nav_panel("Planner", br(), actionButton("open_inputs", "Change Your Product and Assumptions", class = "btn-outline-primary btn-sm phone-only mb-3"), uiOutput("answer"),
      conditionalPanel("output.ready == 'yes'",
        div(class = "controls", radioButtons("view", "Show Results For", c("Average of Next 12 Months" = "year", "Full Effect Once Costs Arrive" = "full"), inline = TRUE), downloadButton("excel", "Download Excel File", class = "btn-primary btn-sm mb-3")),
        uiOutput("stats"),
        result("Gross Margin by Month", hover_plot("months", "320px"), div(class = "help", "The line is the middle case. The shaded area covers ingredient price risk only. It aims to hold 80% of outcomes. In past tests, price ranges like this held 75% at 12 months. Full Effect is month 12 prices once they have worked all the way into cost."),
          tags$details(tags$summary("Show the Numbers"), div(class = "table-responsive", tableOutput("months_table"))), tag = "tag1"),
        layout_columns(col_widths = breakpoints(sm = 12, xl = c(6, 6)),
          result("What Moves Margin from Today", radioButtons("unit", "Show In", c("Margin Points" = "points", "Profit Dollars" = "dollars"), inline = TRUE), hover_plot("bridge", "380px"), uiOutput("bridge_note"), tag = "tag2"),
          result("Which Item Matters Most", hover_plot("ranking", "380px"), div(class = "help", "How far each item could move margin by itself. Each bar runs from a high-price case to a low-price case, with a 10% chance of going past each end."), tag = "tag3")),
        layout_columns(col_widths = breakpoints(sm = 12, xl = c(6, 6)),
          result("What It Takes to Hit the Target", uiOutput("target_text"), tag = "tag4"),
          result("Chance of Missing the Target", tableOutput("chance"), uiOutput("chance_note"), tag = "tag5")))),
    nav_panel("How It Works", br(), div(class = "doc",
      h4("What This Tool Does"), p("It shows how ingredient price changes, hedging, and price increases could move the gross margin of one product. You can change every assumption."),
      h4("How It Works"), tags$ol(
        tags$li("Each ingredient price starts at its latest level and moves by the change you enter."),
        tags$li("Cost doesn't move right away. It follows the average price from an earlier stretch of months, set by the delay."),
        tags$li("The delay starts at 3 to 12 months. Hershey's margin moved in line with a delay of about one to four quarters. That estimate rests mostly on the 2024 cocoa price jump, so try other values."),
        tags$li("The range comes from 2,000 simulated price paths built from past monthly changes since 2009, with all items moving together as they did in the past.")),
      h4("What to Keep in Mind"), tags$ul(
        tags$li("The products are examples. They are not real products, and the shares are not Hershey's recipe or costs."),
        tags$li("The price forecast is no change, because no method reliably beat it in tests. The range matters more than the middle."),
        tags$li("The price ranges aim to hold 80% of outcomes. In past tests they held 75% at 12 months, and only 56% to 58% for packaging and freight. Real outcomes can fall outside them more often than the chart suggests."),
        tags$li("The range covers ingredient prices only. It leaves out changes in labor, tariffs, sales mix, and how long the delay lasts."),
        tags$li("Hedging narrows the range. It doesn't always save money, and this tool leaves out what a hedge costs."),
        tags$li("All costs are treated as costs per unit, so losing volume lowers profit but not the margin percentage in a single month."),
        tags$li("Published prices differ from what a company pays, because of contracts, quality, and freight.")),
      h4("Sources"), p("World Bank Commodity Price Data (CC BY 4.0) for cocoa, US sugar, and Arabica coffee. US Bureau of Labor Statistics producer price indexes for dairy, corn sweetener, packaging, and freight. Hershey's SEC filings for the delay. BLS.gov cannot vouch for the data or analyses derived from these data after retrieval from BLS.gov."),
      p("The code and the dated forecast are on ", tags$a(href = "https://github.com/pct1992-hub/ingredient-cost-margin", target = "_blank", rel = "noopener", "GitHub"), ".")))),
  div(class = "foot", sprintf("By Peter Thompson. Price data through %s. Forecast dated %s. This is an independent analysis. Hershey did not review it or take part in it. It is not investment advice.", data_month, format(D$forecast_date, "%B %d, %Y"))))

server <- function(input, output, session) {
  # Fill the inputs from an example, a ready-made case, or the reset button.
  fill_product <- function(name) { x <- products[[name]]
    updateNumericInput(session, "price", value = x$price); updateNumericInput(session, "cost", value = x$cost)
    for (k in names(item_names)) updateNumericInput(session, paste0("share_", k), value = x$share[[k]]); updateSelectInput(session, "hedge_item", selected = x$hedge) }
  fill_case <- \(name) for (k in items) updateNumericInput(session, paste0("change_", k), value = D$cases[[name]][[k]])
  observeEvent(input$open_inputs, toggle_sidebar("inputs", open = TRUE))
  observeEvent(input$product, fill_product(input$product), ignoreInit = TRUE)
  observeEvent(input$case, if (input$case != own_case) fill_case(input$case), ignoreInit = TRUE)
  changes <- reactive(vapply(items, \(k) as.numeric(input[[paste0("change_", k)]] %||% NA), 0))
  observeEvent(changes(), { now <- changes(); hit <- names(D$cases)[vapply(D$cases, \(x) isTRUE(all.equal(unname(x[items]), unname(now))), NA)]
    want <- if (length(hit)) hit[1] else own_case; if (input$case != want) updateSelectInput(session, "case", selected = want) }, ignoreInit = TRUE)
  observeEvent(input$reset, {
    updateSelectInput(session, "product", selected = names(products)[1]); fill_product(names(products)[1]); updateSelectInput(session, "case", selected = names(D$cases)[1]); fill_case(names(D$cases)[1])
    updateSliderInput(session, "delay", value = defaults$delay); updateCheckboxInput(session, "recent", value = defaults$recent); updateSliderInput(session, "hedge", value = defaults$hedge)
    for (k in c("lock", "raise", "loss", "pack")) updateNumericInput(session, k, value = defaults[[k]]); updateSelectInput(session, "start", selected = defaults$start); updateNumericInput(session, "target", value = NA)
    updateRadioButtons(session, "view", selected = "year"); updateRadioButtons(session, "unit", selected = "points") })

  num <- \(id) { v <- suppressWarnings(as.numeric(input[[id]])); if (length(v)) v else NA_real_ }
  entered <- reactive({ p <- list(price = num("price"), cost = num("cost"), share = vapply(names(item_names), \(k) num(paste0("share_", k)), 0), change = changes(), delay = as.integer(input$delay), recent = isTRUE(input$recent),
      hedge_item = input$hedge_item, hedge = num("hedge"), lock = num("lock"), raise = num("raise"), start = as.integer(input$start), loss = num("loss"), pack = num("pack"))
    t <- num("target"); p$target <- if (is.na(t)) today_margin(p) else t; p }) |> debounce(250)
  trouble <- reactive(problem(entered()))
  plan <- reactive({ req(is.null(trouble())); entered() })
  output$ready <- renderText(if (is.null(trouble())) "yes" else "no"); outputOptions(output, "ready", suspendWhenHidden = FALSE)
  view_name <- reactive(if (input$view == "year") "over the next 12 months" else "once costs fully arrive")
  middle <- reactive(run_plan(plan(), D)); paths <- reactive(run_plan(plan(), D, D$sim))
  is_default <- reactive({ p <- plan(); x <- products[[input$product]]
    isTRUE(all.equal(c(p$price, p$cost, p$share), c(x$price, x$cost, x$share), check.attributes = FALSE)) && all(p$change == 0) && all(p$delay == defaults$delay) && p$recent && p$hedge == 0 && p$raise == 0 && p$pack == 0 && p$loss == defaults$loss && is.na(num("target")) })
  for (i in 1:5) local({ id <- paste0("tag", i); output[[id]] <- renderUI(if (is_default()) span(class = "badge-fc", "Example Product, Forecast Prices") else span(class = "badge-own", "Your Assumptions, Not a Forecast")) })

  output$share_total <- renderUI({ s <- sum(vapply(names(item_names), \(k) num(paste0("share_", k)), 0)); if (is.na(s)) return(div(class = "bad", "Fill in every share. Use 0 for none."))
    if (abs(s - 100) <= 0.05) div(class = "ok", "Total: 100%. Ready to go.") else div(class = "bad", sprintf("Total: %s%%. %s %s points to reach 100%%.", format(round(s, 1)), if (s < 100) "Add" else "Remove", format(round(abs(100 - s), 1)))) })
  output$case_note <- renderText(if (input$case == own_case) "You changed one or more prices yourself." else { moved <- items[D$cases[[input$case]][items] != 0]; s <- vapply(moved, \(k) num(paste0("share_", k)), 0)
    paste0(D$case_notes[[input$case]], if (length(moved) && isTRUE(all(s == 0))) " Your product has no share for this item, so the result doesn't change.") })

  output$answer <- renderUI({
    if (!is.null(trouble())) return(div(class = "notice", strong("One Thing to Fix"), br(), trouble()))
    p <- plan(); m <- total_margin(middle(), input$view); now <- today_margin(p); r <- quantile(total_margin(paths(), input$view), c(.1, .9)); d <- round(m, 1) - round(now, 1)
    div(class = "answer", if (abs(d) < 0.05) sprintf("Margin holds at about %s %s.", pc(m), view_name()) else sprintf("Margin %s from %s today to about %s %s.", if (d < 0) "falls" else "rises", pc(now), pc(m), view_name()),
      sprintf("The range from ingredient prices is %s to %s.", pc(r[[1]]), pc(r[[2]]))) })
  need <- reactive(price_needed(plan(), D, input$view)); odds <- reactive(chance_of_missing(plan(), D, input$view))
  chance_text <- \(x) if (x < 0.5) "Under 1%" else if (x > 99.5) "Over 99%" else pc(x, 0)
  output$stats <- renderUI({ p <- plan(); n <- need(); r <- quantile(total_margin(paths(), input$view), c(.1, .9)); s <- \(name, big, more) div(class = "stat", div(class = "name", name), div(class = "big", big), div(class = "more", more))
    div(class = "stats", s("Margin Today", pc(today_margin(p)), sprintf("Target: %s", pc(p$target))),
      s(if (input$view == "year") "Margin, Next 12 Months" else "Margin, Full Effect", pc(total_margin(middle(), input$view)), sprintf("Range: %s to %s", pc(r[[1]]), pc(r[[2]]))),
      s("Price Increase to Hit Target", if (is.na(n$raise)) "Out of Reach" else if (n$raise == 0) "None" else pc(n$raise), if (is.na(n$raise)) "Try a lower target or an earlier start" else if (n$raise == 0) "The middle case already reaches it" else sprintf("Starting in %s", format(months[p$start], "%B %Y"))),
      s("Chance of Missing Target", chance_text(odds()$chance[odds()$hedge == p$hedge]), if (p$hedge > 0) sprintf("With %s%% locked in", p$hedge) else "With no hedging")) })

  look <- theme_minimal(base_size = 13) + theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(), panel.grid.major.y = element_line(colour = "#e8e8e8", linewidth = 0.3), axis.text = element_text(colour = ink), axis.title = element_text(colour = soft, size = 11), plot.margin = margin(6, 12, 4, 4))
  narrow <- \(id) isTRUE(session$clientData[[paste0("output_", id, "_width")]] < 520)
  month_data <- reactive({ u <- unit_margin(paths()); q <- apply(u, 2, quantile, c(.1, .9)); data.frame(x = c(1:12, 14), name = c(format(months, "%b %Y"), "Full Effect"), mid = as.numeric(unit_margin(middle())), low = q[1, ], high = q[2, ]) })
  output$months <- renderPlot({ d <- month_data(); p <- plan(); y <- d[1:12, ]; f <- d[13, ]; show <- if (narrow("months")) c(1, 5, 9) else c(1, 4, 7, 10)
    ggplot(y, aes(x)) + geom_ribbon(aes(ymin = low, ymax = high), fill = blue, alpha = 0.16) + geom_hline(yintercept = p$target, linetype = "22", colour = soft, linewidth = 0.5) + geom_line(aes(y = mid), colour = blue, linewidth = 1.1) +
      geom_linerange(data = f, aes(ymin = low, ymax = high), colour = blue, alpha = 0.3, linewidth = 5) + geom_point(data = f, aes(y = mid), colour = blue, size = 3.2) +
      annotate("text", x = 0.9, y = p$target, label = "Target", hjust = 0, vjust = -0.5, size = 3.7, colour = soft) +
      scale_x_continuous(breaks = c(show, 14), labels = c(sub(" ", "\n", y$name[show]), "Full\nEffect"), limits = c(0.8, 14.6)) + scale_y_continuous(labels = \(v) paste0(v, "%"), n.breaks = 6) + labs(x = NULL, y = "Gross Margin") + look }, res = 96, alt = reactive(sprintf("Line chart of gross margin by month. The middle case goes from %s in the first month to %s in month 12, with a range from %s to %s in month 12.", pc(month_data()$mid[1]), pc(month_data()$mid[12]), pc(month_data()$low[12]), pc(month_data()$high[12]))))
  output$months_table <- renderTable({ d <- month_data(); r <- middle(); data.frame(Month = d$name, "Unit Cost" = sprintf("$%.3f", r$cost[1, ]), "Selling Price" = sprintf("$%.3f", r$price), "Units (100 = Today)" = sprintf("%.1f", 100 * r$volume), "Gross Margin" = pc(d$mid), Low = pc(d$low), High = pc(d$high), check.names = FALSE) }, align = "r")

  steps <- reactive({ b <- bridge(plan(), D, input$view); u <- input$unit; i <- if (u == "points") 1 else 2; v <- b[[u]]; keep <- b$step != "Smaller Pack" | plan()$pack > 0; from <- attr(b, "start")[i] + cumsum(c(0, v[-length(v)]))
    d <- data.frame(step = b$step, a = from, b = from + v, v = v, kind = ifelse(v >= 0, "up", "down"))[keep, ]
    rbind(data.frame(step = "Today", a = 0, b = attr(b, "start")[i], v = NA, kind = "total"), d, data.frame(step = if (input$view == "year") "Next 12 Months" else "Full Effect ", a = 0, b = attr(b, "end")[i], v = NA, kind = "total")) |> transform(y = rev(seq_len(nrow(d) + 2))) })
  output$bridge <- renderPlot({ d <- steps(); pts <- input$unit == "points"; lab <- if (pts) \(x) pc(x) else \(x) sprintf("$%.2f", x); ends <- d$kind == "total"; r <- range(c(d$a[!ends], d$b)); pad <- max(diff(r), 1) * 0.28; lo <- r[1] - pad
    d$a[ends] <- lo; d$text <- ifelse(ends, lab(d$b), if (pts) signed(d$v) else paste0(ifelse(round(d$v, 2) < 0, "-$", "+$"), sprintf("%.2f", abs(d$v)))); d$text[!ends & abs(round(d$v, 2)) < 0.005] <- if (pts) "0.0" else "$0.00"
    ggplot(d) + geom_segment(aes(x = b, xend = b, y = y, yend = y - 1), data = d[-nrow(d), ], colour = "#cfcfcf", linewidth = 0.4) + geom_rect(aes(xmin = pmin(a, b), xmax = pmax(a, b), ymin = y - 0.32, ymax = y + 0.32, fill = kind)) +
      geom_text(aes(x = pmax(a, b), y = y, label = text), hjust = -0.15, size = 3.7, colour = ink) + scale_fill_manual(values = c(up = blue, down = orange, total = grey), guide = "none") +
      scale_y_continuous(breaks = d$y, labels = trimws(d$step)) + scale_x_continuous(labels = if (pts) \(v) paste0(v, "%") else \(v) paste0("$", v), n.breaks = 5) + coord_cartesian(xlim = c(lo, r[2] + pad * if (!narrow("bridge")) 1 else if (pts) 1.7 else 2.2), expand = FALSE, ylim = c(0.4, nrow(d) + 0.6)) +
      labs(x = if (pts) "Gross Margin" else "Monthly Profit", y = NULL) + look + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e8e8e8", linewidth = 0.3)) }, res = 96, alt = reactive({ d <- steps(); d <- d[!is.na(d$v), ]; paste("Bridge chart from today to next year. Changes:", paste(d$step, signed(d$v), collapse = ", ")) }))
  output$bridge_note <- renderUI({ p <- plan(); old <- total_margin(run_plan(with_(p, change = replace(p$change, , 0), hedge = 0, raise = 0, pack = 0), D), input$view) - today_margin(p)
    div(class = "help", if (p$recent && abs(old) >= 0.05) sprintf("%s points come from price changes that have already happened but haven't reached cost yet. ", signed(old)), if (input$unit == "dollars") "Profit is per month, for every 100 units sold today. ", "Losing volume changes profit dollars, but barely moves the margin percentage. The axis does not start at zero.") })

  ranks <- reactive({ validate(shiny::need(any(plan()$share[items] > 0), "This product has no ingredient, packaging, or freight cost to rank.")); x <- rank_items(plan(), D, input$view); x$y <- rev(seq_len(nrow(x))); x })
  output$ranking <- renderPlot({ d <- ranks(); w <- max(abs(c(d$down, d$up)), 0.1)
    ggplot(d) + geom_rect(aes(xmin = down, xmax = 0, ymin = y - 0.32, ymax = y + 0.32), fill = orange) + geom_rect(aes(xmin = 0, xmax = up, ymin = y - 0.32, ymax = y + 0.32), fill = blue) + geom_vline(xintercept = 0, colour = soft, linewidth = 0.4) +
      geom_text(aes(x = down, y = y, label = signed(down)), hjust = 1.15, size = 3.7, colour = ink) + geom_text(aes(x = up, y = y, label = signed(up)), hjust = -0.15, size = 3.7, colour = ink) +
      scale_y_continuous(breaks = d$y, labels = d$item) + scale_x_continuous(limits = { room <- if (narrow("ranking")) 0.75 else 0.35; c(min(d$down) - room * w, max(d$up) + room * w) }, labels = \(v) signed(v, if (w < 2) 1 else 0), n.breaks = 5) + labs(x = "Change in Margin, in Points", y = NULL) + look + theme(panel.grid.major.y = element_blank(), panel.grid.major.x = element_line(colour = "#e8e8e8", linewidth = 0.3)) }, res = 96, alt = reactive(paste("Bar chart of how far each item could move margin, in points:", paste(ranks()$item, signed(ranks()$down), "to", signed(ranks()$up), collapse = ", "))))

  tip <- function(id, text) output[[paste0(id, "_tip")]] <- renderUI({ h <- input[[paste0(id, "_at")]]; if (is.null(h)) return(NULL); t <- text(h); if (is.null(t)) return(NULL)
    wide <- session$clientData[[paste0("output_", id, "_width")]]; x <- h$coords_css$x; div(class = "tip", style = sprintf("top:%.0fpx;%s", max(0, h$coords_css$y - 20), if (x > wide / 2) sprintf("right:%.0fpx", wide - x + 14) else sprintf("left:%.0fpx", x + 14)), HTML(t)) })
  near <- \(d, v, col) { i <- which.min(abs(d[[col]] - v)); if (length(i) && abs(d[[col]][i] - v) <= 0.8) d[i, ] else NULL }
  tip("months", \(h) { r <- near(month_data(), h$x, "x"); if (!is.null(r)) sprintf("<b>%s</b><br>Middle: %s<br>Range: %s to %s", r$name, pc(r$mid), pc(r$low), pc(r$high)) })
  tip("bridge", \(h) { r <- near(steps(), h$y, "y"); if (!is.null(r)) { f <- if (input$unit == "points") \(x) pc(x, 2) else \(x) sprintf("$%.2f", x); if (is.na(r$v)) sprintf("<b>%s</b><br>%s", r$step, f(r$b)) else sprintf("<b>%s</b><br>From %s to %s", r$step, f(r$a), f(r$b)) } })
  tip("ranking", \(h) { r <- near(ranks(), h$y, "y"); if (!is.null(r)) sprintf("<b>%s</b><br>High price: %s points<br>Low price: %s points", r$item, signed(r$down, 2), signed(r$up, 2)) })

  output$target_text <- renderUI({ p <- plan(); n <- need(); when <- format(months[p$start], "%B %Y"); extra <- if (p$raise > 0) p(class = "help", sprintf("This is the total increase from today's price. It replaces the %s you entered.", pc(p$raise)))
    if (is.na(n$raise)) return(tagList(p(sprintf("No price increase starting in %s reaches %s %s with these numbers.", when, pc(p$target), view_name())), p("Try an earlier start, a lower target, or a smaller volume loss.")))
    if (n$raise == 0) return(p(sprintf("No price increase is needed. The middle case reaches %s without one.", pc(p$target))))
    tagList(p(sprintf("Raise the price by %s, to $%s, starting in %s.", strong(pc(n$raise)), formatC(p$price * (1 + n$raise / 100), format = "f", digits = if (p$price < 10) 3 else 2), when) |> HTML()),
      if (is.finite(n$can_lose)) p(HTML(sprintf("That pays off as long as you lose less than %s of your volume, compared with keeping today's price.", strong(pc(n$can_lose))))),
      p(sprintf("Your entry of %s lost for each 1%% implies losing %s, so the increase %s.", pc(p$loss), pc(n$loses), if (n$loses < n$can_lose) "would pay off" else "would not pay off")), extra) })
  output$chance <- renderTable({ d <- odds(); p <- plan(); name <- item_names[[p$hedge_item]]; data.frame("Share Locked In" = ifelse(d$hedge == 0, "No Hedging", paste0(d$hedge, "% of ", name, ifelse(d$hedge == p$hedge, " (Your Entry)", ""))), "Chance of Missing" = vapply(d$chance, chance_text, ""), check.names = FALSE) }, width = "100%", align = "lr")
  output$chance_note <- renderUI({ p <- plan(); d <- odds(); div(class = "help", sprintf("The target is %s. The chance covers ingredient price risk only. ", pc(p$target)), if (p$share[[p$hedge_item]] == 0) sprintf("%s has no share of this product's cost, so locking it in changes nothing. ", item_names[[p$hedge_item]]),
    if (total_margin(middle(), input$view) < p$target - 0.05) "The middle case is already below the target, so missing it is likely unless you act. ",
    if (tail(d$chance, 1) > d$chance[1] + 0.5) "Hedging raises the chance here because it locks in a price that already misses the target, and gives up the cases where prices fall.") })
  output$excel <- downloadHandler(filename = \() paste0("ingredient-margin-planner-", Sys.Date(), ".xlsx"), content = \(file) openxlsx::saveWorkbook(plan_workbook(plan(), D, input$product, input$case), file, overwrite = TRUE))
}
shinyApp(ui, server)
