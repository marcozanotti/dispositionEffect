context("evaluate_portfolio")

p <- data.frame("asset" = LETTERS[1:6], "quantity" = c(0, 2, 2, 2, 2, NA), "price" = c(0, 15, 10, 15, 10, NA))
m <- data.frame("asset" = LETTERS[1:6], "price" = c(5, 10, 15, 10, 15, 5))

test_that("evaluate_portfolio works", {
	expect_equal(evaluate_portfolio(p, m), 0)
	expect_equal(evaluate_portfolio(p[c(1, 2, 4), ], m), -20)
	expect_equal(evaluate_portfolio(p[c(1, 3, 5), ], m), 20)
})

test_that("evaluate_portfolio works (missing or duplicated market prices)", {
	p <- data.frame("asset" = c("A", "B", "C"), "quantity" = c(10, 10, 10), "price" = c(1, 100, 5))
	m <- data.frame("asset" = c("A", "C"), "price" = c(2, 6))

	# assets without a market price are excluded
	expect_equal(evaluate_portfolio(p, m), 20)
	expect_equal(evaluate_portfolio(p, rbind(m, data.frame("asset" = "B", "price" = NA))), 20)
	# duplicated prices are counted once
	expect_equal(evaluate_portfolio(p, m[c(1, 2, 2), ]), 20)
	expect_equal(evaluate_portfolio(p[1, ], m[c(1, 1), ]), 10)
	# no market prices
	expect_equal(evaluate_portfolio(p, m[0, ]), 0)
})
