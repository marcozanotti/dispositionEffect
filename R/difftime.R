#' @name difference_in_time
#'
#' @title Difference in time
#'
#' @description Financial implementation of
#'   \code{base::\link[base:difftime]{difftime}}, that takes into account
#'   trading day horizons (including pre and after market hours.)
#'   Market hours are expressed in the time zone of \code{to}.
#'
#' @param from POSIXct for the initial date.
#' @param to POSIXct for the final date.
#' @param pre_market numeric or character representing the hour of the day at
#'   which the pre-market begins.
#' @param after_market numeric or character representing the hour of the day at
#'   which the after-market ends.
#' @param units Character string specifying a time unit.
#'   (See \code{base::\link[base:difftime]{difftime}}).
#' @param time_threshold Character in the format "value units" indicating the
#'   time threshold at which the computed financial difftime has to be evaluated
#'   (for instance "05 mins" or "20 hours").
#'   The allowed units are "secs", "mins", "hours", "days" and "weeks"
#'   (See \code{base::\link[base:difftime]{difftime}}).
#'
#' @return
#'   \describe{
#'     \item{\code{difftime_financial}}{returns a numeric value in hours.
#'       To convert in a different time unit use
#'       \code{base::\link[base:as.numeric]{as.numeric}} and specify the
#'       \code{units} argument (units = c("secs", "mins", "hours", "days",
#'       "weeks")).}
#'     \item{\code{difftime_compare}}{returns a character string whose possible
#'       values are "greater" or "smaller", indicating whether the
#'       \code{difftime_financial} evaluated between the two dates is greater or
#'       smaller than the chosen threshold.}
#'   }
#'
#' @seealso \code{base::\link[base:difftime]{difftime}}
NULL


#' @describeIn difference_in_time Extension of the
#'   \code{base::\link[base:difftime]{difftime}} function to calculate the
#'   actual financial difftime taking into account pre and after market
#'   moments and financial markets closing days.
#' @export
difftime_financial <- function(from, to, pre_market = 08,	after_market = 22, units = "hours") {

	units <- match.arg(units, c("secs", "mins", "hours", "days", "weeks"))
	unit_secs <- c(secs = 1, mins = 60, hours = 3600, days = 86400, weeks = 604800)[[units]]

	# dates and market hours are evaluated in the time zone of 'to',
	# so that the result does not depend on the system time zone
	tz <- lubridate::tz(to)
	from <- as.POSIXlt(from, tz = tz)
	to <- as.POSIXlt(to, tz = tz)

	if (from$wday %in% c(0, 6)) {
		warning("from argument is not a valid trading day.")
	}
	if (to$wday %in% c(0, 6)) {
		warning("to argument is not a valid trading day.")
	}

	from_day <- as.numeric(as.Date(from)) # days since 1970-01-01
	to_day <- as.numeric(as.Date(to))
	if (to_day < from_day) {
		stop("to argument must not be on an earlier date than from argument.")
	}

	# seconds since midnight, limited to market hours
	open <- pre_market * 3600
	close <- after_market * 3600
	from_secs <- min(from$hour * 3600 + from$min * 60 + from$sec, close) # upper bound first day
	to_secs <- max(to$hour * 3600 + to$min * 60 + to$sec, open) # lower bound last day

	if (from_day == to_day) {
		# if same date, then simple difference
		res <- to_secs - from_secs
	} else {
		# if different dates, then consider the working days between the two dates
		len <- count_weekdays(from_day, to_day) - 2 # num working days -2 (first and last)
		if (len < 0) { # dates are weekend days
			res <- 0
		} else {
			res <- len * (close - open) + (close - from_secs) + (to_secs - open)
		}
	}

	return(res / unit_secs)

}


# Number of weekdays (Mon-Fri) between two dates, both included.
# Dates are expressed as number of days since 1970-01-01, that was a Thursday.
count_weekdays <- function(from_day, to_day) {

	# weekdays from Monday 1969-12-29 up to the day before 'day'
	weekdays_before <- function(day) {
		n <- day + 3
		5 * (n %/% 7) + min(n %% 7, 5)
	}

	return(weekdays_before(to_day + 1) - weekdays_before(from_day))

}


#' @describeIn difference_in_time Comparison of the \code{difftime_financial}
#'   with respect to a given time threshold.
#' @keywords internal
difftime_compare <- function(from, to, time_threshold = "0 mins") {
	# units = c("secs", "mins", "hours", "days", "weeks")

	if (length(strsplit(time_threshold, "\\s")[[1]]) <= 1) {
		stop(paste("Please correctly specify the time_threshold argument. Possibly a space is missing."))
	}

	chrs <- unlist(strsplit(time_threshold, "\\s"))
	units <- chrs[2]
	value <- as.numeric(chrs[1])

	if (value != 0) {
		dtt_diff <- difftime_financial(from, to, units = units)
		if (dtt_diff >= value) {
			res <- "greater"
		} else {
			res <- "smaller"
		}
	} else {
		res <- "greater"
	}

	return(res)

}
