context("closest_market_price")

m <- data.frame(
	"asset" = c("A", "A", "A", "B", "B", "B"),
	"datetime" = as.POSIXct(c("2021-01-01 10:00:00", "2021-01-01 10:45:00", "2021-02-01 10:00:00",
														"2021-01-01 10:00:00", "2021-01-01 10:45:00", "2021-02-01 10:00:00")),
	"price" = c(10, 100, 150, 2, 0.5, 1000)
)

test_that("closest_market_price works", {
	expect_equivalent(closest_market_price("A", as.POSIXct("2021-01-01 10:40:00"), m), m[1, ])
	expect_equivalent(closest_market_price("A", as.POSIXct("2021-01-01 10:45:00"), m), m[2, ])
	expect_equivalent(closest_market_price("B", as.POSIXct("2021-02-01 10:00:00"), m), m[6, ])
	expect_equivalent(closest_market_price("B", as.POSIXct("2022-01-01 10:45:00"), m), m[6, ])
	expect_equal(closest_market_price("A", as.POSIXct("2021-01-01 10:40:00"), m, price_only = TRUE), 10)
})

test_that("closest_market_price works (multiple assets)", {
	dtt <- as.POSIXct("2021-01-01 11:00:00")
	res <- data.frame("asset" = c("A", "B"), "datetime" = m$datetime[c(2, 5)], "price" = c(100, 0.5))

	# results are sorted by asset, whatever the order of the asset argument
	expect_equal(closest_market_price(c("B", "A"), dtt, m), res)
	expect_equal(closest_market_price(c("A", "B"), dtt, m, price_only = TRUE), c(100, 0.5))
	expect_equal(closest_market_price(c("A", "B"), dtt, m, substitute_datetime = TRUE)$datetime, c(dtt, dtt))
	# exact match
	expect_equal(nrow(closest_market_price(c("A", "B"), dtt, m, exact = TRUE)), 0)
	expect_equal(closest_market_price(c("A", "B"), m$datetime[2], m, exact = TRUE), res)
	# no prices available
	expect_equal(nrow(closest_market_price("C", dtt, m)), 0)
	expect_equal(nrow(closest_market_price("A", as.POSIXct("2020-01-01 10:00:00"), m)), 0)
})

test_that("closest_market_price does not depend on the order of market prices", {
	dtt <- as.POSIXct("2021-01-01 11:00:00")
	expect_equal(
		closest_market_price(c("A", "B"), dtt, m[c(6, 2, 4, 3, 5, 1), ]),
		closest_market_price(c("A", "B"), dtt, m)
	)
	expect_equal(
		closest_market_price(c("A", "B"), dtt, m[6:1, ]),
		closest_market_price(c("A", "B"), dtt, m)
	)
})
