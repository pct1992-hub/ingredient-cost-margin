# The math behind the Ingredient Margin Planner. No screen code here, so tests can check it.
# Prices are multiples of today's price (the last month of data = 1). Columns 1 to 12 are the next 12 months.
# Column 13 is the full effect: month 12 prices once they have worked all the way into cost.
items <- c("cocoa", "sugar", "dairy", "corn_sweetener", "coffee", "packaging", "freight")
item_names <- c(cocoa = "Cocoa", sugar = "Sugar", dairy = "Dairy", corn_sweetener = "Corn Sweetener", coffee = "Coffee",
                packaging = "Packaging", freight = "Freight", labor = "Labor and Other")
recipe_items <- c("cocoa", "sugar", "dairy", "corn_sweetener", "coffee")      # what a smaller pack uses less of

products <- list(                                # made-up examples, not real products
  "Chocolate Bar" = list(price = 1.00, cost = 0.60, share = c(cocoa = 20, sugar = 10, dairy = 9, corn_sweetener = 3, coffee = 0, packaging = 12, freight = 6, labor = 40), hedge = "cocoa"),
  "Bottled Coffee" = list(price = 1.80, cost = 1.00, share = c(cocoa = 0, sugar = 6, dairy = 14, corn_sweetener = 0, coffee = 12, packaging = 26, freight = 10, labor = 32), hedge = "coffee"),
  "Blank Product" = list(price = NA, cost = NA, share = setNames(rep(0, 8), names(item_names)), hedge = "cocoa"))
defaults <- list(delay = c(3, 12), recent = TRUE, hedge = 0, lock = 0, raise = 0, start = 2, loss = 1, pack = 0)

# How much one cost item has moved by each month. Cost follows the average price from delay[1] to delay[2] months earlier.
cost_factor <- function(future, past, delay) {
  n <- nrow(future); k <- length(past); all <- cbind(matrix(past, n, k, byrow = TRUE), future)
  base <- mean(past[(k - delay[2]):(k - delay[1])])
  by_month <- vapply(1:12, \(t) rowMeans(all[, (k + t - delay[2]):(k + t - delay[1]), drop = FALSE]), numeric(n))
  matrix(c(by_month, future[, 12]), n) / base
}

# One ingredient's cost compared with today, after the price change, the hedge, and the delay.
item_cost <- function(p, D, k, move = matrix(1, 1, 12)) {
  future <- move * (1 + p$change[[k]] / 100)
  if (k == p$hedge_item && p$hedge > 0) future <- p$hedge / 100 * (1 + p$lock / 100) + (1 - p$hedge / 100) * future
  cost_factor(future, if (p$recent) D$history[, k] else rep(1, nrow(D$history)), p$delay)
}

# Work out price, unit cost, and volume for every month. paths = NULL gives the single middle case.
run_plan <- function(p, D, paths = NULL, only = NULL) {
  n <- if (is.null(paths)) 1 else dim(paths)[1]; on <- c(1:12, 99) >= p$start            # the full effect always includes the actions
  share <- p$share / 100; less <- ifelse(on, 1 - p$pack / 100, 1)
  cost <- matrix(share[["labor"]], n, 13)
  for (k in items) if (share[[k]] > 0) {
    f <- item_cost(p, D, k, if (is.null(paths) || (!is.null(only) && k != only)) matrix(1, n, 12) else paths[, , k])
    if (k %in% recipe_items) f <- sweep(f, 2, less, "*")
    cost <- cost + share[[k]] * f
  }
  price <- p$price * ifelse(on, 1 + p$raise / 100, 1); volume <- ifelse(on, max(0, 1 - p$loss * p$raise / 100), 1)
  list(cost = p$cost * cost, price = price, volume = volume)
}
unit_margin <- \(r) 100 * (1 - sweep(r$cost, 2, r$price, "/"))
# One number per case: "year" is total profit over total sales for 12 months, "full" is column 13.
period <- \(view) if (view == "year") 1:12 else 13
total_margin <- function(r, view) { j <- period(view); s <- r$price[j] * r$volume[j]
  100 * (1 - as.numeric(r$cost[, j, drop = FALSE] %*% r$volume[j]) / sum(s)) }
total_profit <- function(r, view) { j <- period(view); as.numeric(100 * (sum(r$price[j] * r$volume[j]) - r$cost[, j, drop = FALSE] %*% r$volume[j])) / length(j) }  # per 100 units sold today, per month
today_margin <- \(p) 100 * (1 - p$cost / p$price)
with_ <- \(p, ...) modifyList(p, list(...))

# From today's result to next year's, one change at a time.
bridge <- function(p, D, view) {
  steps <- list(); q <- with_(p, hedge = 0, pack = 0, raise = 0)
  frozen <- p$share; frozen[["labor"]] <- 100; frozen[items] <- 0; add <- \(z, s) { z$share <- s; z }
  prev <- add(q, frozen); vals <- list(prev)
  for (k in items[p$share[items] > 0]) { frozen[[k]] <- p$share[[k]]; frozen[["labor"]] <- frozen[["labor"]] - p$share[[k]]; vals[[item_names[[k]]]] <- add(q, frozen) }
  vals[["Hedging"]] <- q <- with_(q, hedge = p$hedge)
  vals[["Smaller Pack"]] <- q <- with_(q, pack = p$pack)
  vals[["Price Increase"]] <- q <- with_(q, raise = p$raise, loss = 0)
  vals[["Volume Lost"]] <- with_(q, loss = p$loss)
  m <- vapply(vals, \(z) total_margin(run_plan(z, D), view), 0); d <- vapply(vals, \(z) total_profit(run_plan(z, D), view), 0)
  data.frame(step = names(vals)[-1], points = diff(m), dollars = diff(d), row.names = NULL) |> structure(start = c(m[[1]], d[[1]]), end = c(tail(m, 1)[[1]], tail(d, 1)[[1]]))
}

# The price increase that brings the middle case to the target, from the chosen start month.
price_needed <- function(p, D, view) {
  gap <- \(x) total_margin(run_plan(with_(p, raise = x), D), view) - p$target
  if (gap(0) >= -1e-9) return(list(raise = 0, can_lose = NA, loses = 0))
  top <- if (p$loss > 0) min(300, 100 / p$loss * 0.95) else 300; g <- vapply(seq(0, top, length.out = 200), gap, 0); i <- which(g >= 0)[1]
  if (is.na(i)) return(list(raise = NA, can_lose = NA, loses = NA))
  x <- uniroot(gap, seq(0, top, length.out = 200)[c(i - 1, i)], tol = 1e-8)$root
  j <- if (view == "year") p$start:12 else 13; cost <- run_plan(with_(p, raise = 0), D)$cost[1, j]
  before <- sum(p$price - cost); after <- sum(p$price * (1 + x / 100) - cost)
  list(raise = x, can_lose = 100 * (1 - before / after), loses = p$loss * x)
}

chance_of_missing <- function(p, D, view) {
  h <- sort(unique(c(0, p$hedge, 100)))
  data.frame(hedge = h, chance = vapply(h, \(x) 100 * mean(total_margin(run_plan(with_(p, hedge = x), D, D$sim), view) < p$target - 1e-9), 0))
}

# How far each item alone could move margin: the middle 80% of outcomes with every other price at its middle case.
rank_items <- function(p, D, view) {
  k <- items[p$share[items] > 0]; mid <- total_margin(run_plan(p, D), view)
  x <- do.call(rbind, lapply(k, \(i) { q <- quantile(total_margin(run_plan(p, D, D$sim, only = i), view), c(.1, .9)) - mid; data.frame(item = item_names[[i]], down = min(q[[1]], 0), up = max(q[[2]], 0)) }))
  x[order(x$down - x$up), ]
}

# What stops the planner from working, in plain words. NULL means everything is fine.
problem <- function(p) {
  total <- sum(p$share)
  if (is.na(p$price) || is.na(p$cost)) return("Enter a selling price and a cost per unit to begin.")
  if (p$price <= 0 || p$cost <= 0) return("The selling price and the cost per unit must both be more than zero.")
  if (anyNA(p$share)) return("Fill in every cost share. Use 0 for anything your product doesn't use.")
  if (any(p$share < 0)) return("Cost shares can't be negative. Use 0 for anything your product doesn't use.")
  if (abs(total - 100) > 0.05) return(sprintf("The cost shares add up to %s%%. %s %s points %s to reach 100%%.", format(round(total, 1)),
    if (total < 100) "Add" else "Remove", format(round(abs(100 - total), 1)), if (total < 100) "to one or more shares" else "from one or more shares"))
  if (anyNA(p$change)) return("Fill in every price change. Use 0 for no change.")
  if (any(p$change <= -100)) return("A price can't fall by 100% or more.")
  if (anyNA(c(p$lock, p$raise, p$loss, p$pack))) return("Fill in every box in the hedging and response sections. Use 0 for none.")
  if (p$raise < 0 || p$raise > 100) return("Enter a price increase from 0% to 100%.")
  if (p$loss < 0 || p$loss > 10) return("Enter a volume loss from 0% to 10% for each 1% of price increase.")
  if (p$loss * p$raise >= 100) return("With these numbers the price increase would lose every sale. Lower the increase or the volume loss.")
  if (p$pack < 0 || p$pack > 50) return("Enter a pack size cut from 0% to 50%.")
  if (p$lock <= -100) return("The locked price must be more than zero.")
  if (is.na(p$target) || p$target >= 100) return("Enter a target margin below 100%.")
  NULL
}
