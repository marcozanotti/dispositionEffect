context("portfolio_compute")

test_that("portfolio_compute works (arg method)", {
	# skip_on_cran()
	expect_equal(portfolio_compute(investor, marketprices, method = "none"), portfolio_results[, c(1:5)])
	expect_equal(portfolio_compute(investor, marketprices, method = "none", progress = TRUE), portfolio_results[, c(1:5)])
	expect_equal(portfolio_compute(investor, marketprices, method = "count"), portfolio_results[, c(1:5, 6:9)])
	expect_equal(portfolio_compute(investor, marketprices, method = "total"), portfolio_results[, c(1:5, 10:13)])
	expect_equal(portfolio_compute(investor, marketprices, method = "value"), portfolio_results[, c(1:5, 14:17)])
	expect_equal(portfolio_compute(investor, marketprices, method = "duration"), portfolio_results[, c(1:5, 18:21)], tolerance = 0.001)
	expect_equal(portfolio_compute(investor, marketprices, method = "all"), portfolio_results, tolerance = 0.001)
})

test_that("portfolio_compute works (arg allow_short)", {
	# skip_on_cran()
	expect_type(portfolio_compute(investor, marketprices, allow_short = FALSE), "list")
})

test_that("portfolio_compute works (arg exact_market_prices)", {
	# skip_on_cran()
	expect_equal(
		portfolio_compute(investor, marketprices, exact_market_prices = TRUE),
		portfolio_compute(investor, marketprices, exact_market_prices = FALSE)
	)
})

test_that("portfolio_compute works (arg time_threshold)", {
	# skip_on_cran()
	expect_equal(portfolio_compute(investor, marketprices, time_threshold = "5 mins"), portfolio_results[, 1:9], tolerance = 0.001)
	expect_type(portfolio_compute(investor, marketprices, time_threshold = "30 days"), "list")
})

test_that("portfolio_compute works (arg portfolio_driven_DE)", {
	# skip_on_cran()
	expect_type(portfolio_compute(investor, marketprices, method = "all", portfolio_driven_DE = TRUE), "list")
})

test_that("portfolio_compute works (arg time_series_DE)", {
	# skip_on_cran()
	expect_type(portfolio_compute(investor, marketprices, time_series_DE = TRUE), "list")
	expect_type(portfolio_compute(investor, marketprices, method = "value", time_series_DE = TRUE), "list")
	expect_type(portfolio_compute(investor, marketprices, method = "all", time_series_DE = TRUE), "list")
})

test_that("portfolio_compute works (arg assets_time_series_DE)", {
	# skip_on_cran()
	expect_type(
		portfolio_compute(investor, marketprices, time_series_DE = TRUE, assets_time_series_DE = "ACO"),
		"list"
	)
	expect_type(
		portfolio_compute(investor, marketprices, method = "value", time_series_DE = TRUE, assets_time_series_DE = "ACO"),
		"list"
	)
	expect_type(
		portfolio_compute(investor, marketprices, method = "all", time_series_DE = TRUE, assets_time_series_DE = "ACO"),
		"list"
	)
})

investor_error <- investor
names(investor_error) <- c("investors", "types", "asset", "quantity", "price", "datetime")
investor_error2 <- investor
investor_error2$type[1] <- "Buy"
marketprices_error <- marketprices
names(marketprices_error) <- c("assets", "datetime", "price")
marketprices_error2 <- marketprices
marketprices_error2 <- marketprices_error2[-c(11:60), ]

test_that("portfolio_compute works (initial checks)", {
	# skip_on_cran()
	expect_error(portfolio_compute(investor_error, marketprices))
	expect_error(portfolio_compute(investor, marketprices_error))
	expect_error(portfolio_compute(investor_error2, marketprices))
	expect_error(portfolio_compute(investor, marketprices, method = "new"))
	expect_error(portfolio_compute(investor, marketprices, time_threshold = "1 month"))
	expect_warning(portfolio_compute(investor, marketprices, method = "total", time_series_DE = TRUE))
	expect_warning(portfolio_compute(investor, marketprices, method = "duration", time_series_DE = TRUE))
	expect_warning(portfolio_compute(investor, marketprices, method = "none", time_series_DE = TRUE))
	expect_warning(portfolio_compute(investor, marketprices, portfolio_driven_DE = TRUE, time_series_DE = TRUE))
	expect_warning(portfolio_compute(investor, marketprices_error2))
	expect_warning(portfolio_compute(investor, marketprices, assets_time_series_DE = "AC"))
	expect_error(portfolio_compute(investor, marketprices, time_series_DE = TRUE, assets_time_series_DE = "AC"))
})

test_that("portfolio_compute works (assets_time_series_DE with similar names)", {
	trx <- data.frame(
		"investor" = "INV",
		"type" = c("B", "B", "S", "S", "B", "S", "S", "B"),
		"asset" = c("B", "AB", "B", "AB", "B", "AB", "B", "AB"),
		"quantity" = c(10, 10, 2, 3, 4, 2, 5, 1),
		"price" = c(10, 20, 12, 18, 9, 25, 8, 22),
		"datetime" = as.POSIXct("2021-01-04 10:00:00", tz = "UTC") + 86400 * c(0:4, 7:9)
	)
	prices <- expand.grid("asset" = c("B", "AB"), "datetime" = trx$datetime, stringsAsFactors = FALSE)
	prices$price <- c(10, 21, 11, 20, 12, 19, 13, 18, 9, 23, 11, 25, 8, 24, 12, 22)

	compute_ts <- function(assets, method) {
		res <- portfolio_compute(trx, prices, method = method, time_series_DE = TRUE, assets_time_series_DE = assets)
		res[[2]]
	}

	for (method in c("count", "value", "all")) {
		both <- compute_ts(c("B", "AB"), method)
		for (asset in c("B", "AB")) {
			alone <- compute_ts(asset, method)
			cols <- grep(paste0("^", asset, "_"), names(alone), value = TRUE)
			expect_length(cols, ifelse(method == "all", 4, 2))
			expect_equal(both[cols], alone[cols], info = paste(method, asset))
		}
	}
})
