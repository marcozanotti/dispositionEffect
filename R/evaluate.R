#' @name evaluate
#'
#' @title Portfolio evaluation
#'
#' @description Calculate the portfolio value as the sum of each
#'   asset portfolio quantity times the excess return of each asset
#'   with respect to the market.
#'
#' @param portfolio Data frame of the investor's portfolio at time t.
#' @inheritParams closest_market_price
#'
#' @return The portfolio value. Assets without a market price are excluded.
#
#' @seealso \code{\link{portfolio_compute}}, \code{\link{gains_losses}},
#'   \code{\link{closest_market_price}}
#'
#' @export
evaluate_portfolio <- function(portfolio, market_prices) {

	# remove asset with missing qty
	portfolio <- portfolio[!is.na(portfolio$quantity) & portfolio$quantity != 0, ]
	# match market prices to the assets still into portfolio
	prices <- market_prices$price[match(portfolio$asset, market_prices$asset)]

	# assets without a market price are excluded
	value <- sum(portfolio$quantity * (prices - portfolio$price), na.rm = TRUE)

	return(value)

}
