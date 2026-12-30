# Checks on the planner's math. Run: Rscript tests/test_app.R
library(testthat); source("app/planner.R"); D <- readRDS("app/data/planner_data.rds")
plan <- function(name = "Chocolate Bar", ...) { x <- products[[name]]
  p <- c(list(price = x$price, cost = x$cost, share = x$share, change = setNames(rep(0, 7), items), hedge_item = x$hedge), defaults); p$target <- today_margin(p); modifyList(p, list(...)) }
chg <- \(...) replace(setNames(rep(0, 7), items), names(c(...)), c(...))
test_that("example shares add to 100%", { for (n in names(products)[1:2]) expect_equal(sum(products[[n]]$share), 100) })
test_that("nothing changes when no price moves and recent changes are left out", {
  p <- plan(recent = FALSE); expect_equal(as.numeric(unit_margin(run_plan(p, D))), rep(40, 13)); expect_equal(price_needed(p, D, "year")$raise, 0) })
test_that("a 10% cocoa rise with no delay adds share times 10% to cost", {
  p <- plan(recent = FALSE, delay = c(0, 0), change = chg(cocoa = 10)); expect_equal(unique(round(as.numeric(run_plan(p, D)$cost), 10)), 0.6 * 1.02) })
test_that("the delay holds back a change, then lets it through evenly", {
  p <- plan(recent = FALSE, delay = c(3, 6), change = chg(cocoa = 10)); f <- (run_plan(p, D)$cost[1, ] / 0.6 - 1) / 0.02
  expect_equal(round(f, 8), c(0, 0, 0, .25, .5, .75, 1, 1, 1, 1, 1, 1, 1)) })
test_that("recent price changes work through by hand for one month", {
  p <- plan(); h <- D$history; w <- p$share[items] / 100; month1 <- vapply(items, \(k) mean(h[8:17, k]) / mean(h[7:16, k]), 0)
  expect_equal(run_plan(p, D)$cost[1, 1], 0.6 * (0.40 + sum(w * month1))) })
test_that("full cover at today's price removes one item's risk", {
  p <- plan(hedge = 100); x <- rank_items(p, D, "full"); expect_equal(c(x$down[x$item == "Cocoa"], x$up[x$item == "Cocoa"]), c(0, 0))
  spread <- \(h) diff(quantile(total_margin(run_plan(plan(hedge = h), D, D$sim), "full"), c(.1, .9))); expect_lt(spread(100), spread(50)); expect_lt(spread(50), spread(0)) })
test_that("the bridge adds up from today to next year in both units", {
  p <- plan(change = chg(cocoa = 50, sugar = -10), hedge = 40, lock = 5, raise = 6, start = 4, loss = 1.5, pack = 3)
  for (v in c("year", "full")) { b <- bridge(p, D, v); r <- run_plan(p, D); s <- attr(b, "start"); e <- attr(b, "end")
    expect_equal(s, c(40, 40)); expect_equal(s[1] + sum(b$points), total_margin(r, v)); expect_equal(s[2] + sum(b$dollars), total_profit(r, v)); expect_equal(e, c(total_margin(r, v), total_profit(r, v))) } })
test_that("the price increase found reaches the target, and the volume limit breaks even", {
  p <- plan(change = chg(cocoa = 50), start = 3); for (v in c("year", "full")) { n <- price_needed(p, D, v)
    expect_equal(total_margin(run_plan(modifyList(p, list(raise = n$raise)), D), v), p$target, tolerance = 1e-6)
    even <- modifyList(p, list(raise = n$raise, loss = n$can_lose / n$raise)); expect_equal(total_profit(run_plan(even, D), v), total_profit(run_plan(p, D), v), tolerance = 1e-6) } })
test_that("bad entries are explained, and good ones pass", {
  expect_null(problem(plan())); s <- products[[1]]$share; s[["cocoa"]] <- 25; expect_match(problem(plan(share = s)), "add up to 105%. Remove 5 points")
  b <- plan("Blank Product"); expect_match(problem(b), "Enter a selling price") })
test_that("saved data is complete and in the right order", { expect_equal(dim(D$sim), c(2000, 12, 7)); expect_equal(unname(D$history[19, ]), rep(1, 7)); expect_false(anyNA(D$sim)); expect_setequal(colnames(D$history), items) })
p <- plan(); for (v in c("year", "full")) { cat("\n", v, "middle", round(total_margin(run_plan(p, D), v), 2), " range", round(quantile(total_margin(run_plan(p, D, D$sim), v), c(.1, .9)), 1), "\n"); print(chance_of_missing(p, D, v)); print(unlist(price_needed(p, D, v))); print(bridge(p, D, v)); print(rank_items(p, D, v)) }
print(round(unit_margin(run_plan(p, D)), 1)); print(system.time(for (i in 1:5) chance_of_missing(p, D, "year")) / 5)
