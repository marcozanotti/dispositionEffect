context("difftime_financial")

from <- as.POSIXct("2021-01-04 09:00:00", tz = "UTC")
to <- as.POSIXct("2021-01-04 18:00:00", tz = "UTC")

test_that("difftime_financial works (same date)", {
	expect_equal(difftime_financial(from, to), 9)
	expect_equal(difftime_financial(from, to, units = "mins"), 9 * 60)
	expect_equal(difftime_financial(from, to, units = "days"), 9 / 24)
})

from <- as.POSIXct("2021-01-04 09:00:00", tz = "UTC")
to <- as.POSIXct("2021-01-05 18:00:00", tz = "UTC")

test_that("difftime_financial works (different dates)", {
	expect_equal(difftime_financial(from, to), 23)
	expect_equal(difftime_financial(from, to, units = "mins"), 23 * 60)
	expect_equal(difftime_financial(from, to, units = "days"), 23 / 24)
})

from <- as.POSIXct("2021-01-09 23:00:00", tz = "UTC")
to <- as.POSIXct("2021-01-10 06:00:00", tz = "UTC")

test_that("difftime_financial works (weekends)", {
	expect_warning(difftime_financial(from, to))
})


test_that("difftime_financial does not depend on the system time zone", {
	old_tz <- Sys.getenv("TZ", unset = NA)
	on.exit(if (is.na(old_tz)) Sys.unsetenv("TZ") else Sys.setenv(TZ = old_tz))

	from <- as.POSIXct("2021-01-04 10:00:00", tz = "UTC")
	from_late <- as.POSIXct("2021-01-04 23:00:00", tz = "UTC") # after market
	to <- as.POSIXct("2021-01-05 10:00:00", tz = "UTC")
	to_early <- as.POSIXct("2021-01-05 06:00:00", tz = "UTC") # before pre-market
	from_no_tz <- from
	attr(from_no_tz, "tzone") <- NULL

	for (tz in c("UTC", "Pacific/Auckland", "America/New_York", "Asia/Kolkata")) {
		Sys.setenv(TZ = tz)
		expect_equal(difftime_financial(from, to), 14, info = tz)
		expect_equal(difftime_financial(from_late, to), 2, info = tz)
		expect_equal(difftime_financial(from, to_early), 12, info = tz)
		expect_equal(difftime_financial(from_no_tz, to), 14, info = tz)
	}
})

test_that("difftime_financial works (trading days and market hours)", {
	utc <- function(x) as.POSIXct(x, tz = "UTC")
	fri <- utc("2021-01-08 20:00:00")
	mon <- utc("2021-01-11 10:00:00")

	# across a weekend: 2 hours on Friday + 2 hours on Monday
	expect_equal(difftime_financial(fri, mon), 4)
	expect_equal(difftime_financial(fri, mon, units = "mins"), 4 * 60)
	expect_equal(difftime_financial(fri, mon, units = "days"), 4 / 24)
	# three weeks: 14 full days of 14 hours + 12 hours + 2 hours
	expect_equal(difftime_financial(utc("2021-01-04 10:00:00"), utc("2021-01-25 10:00:00")), 210)
	# after market to before pre-market of the next day
	expect_equal(difftime_financial(utc("2021-01-04 23:00:00"), utc("2021-01-05 06:00:00")), 0)
	# custom market hours: 7 hours + 8 hours + 1 hour
	expect_equal(
		difftime_financial(utc("2021-01-04 10:00:00"), utc("2021-01-06 10:00:00"), pre_market = 9, after_market = 17),
		16
	)
	# time zone different from UTC
	expect_equal(
		difftime_financial(
			as.POSIXct("2021-01-08 20:00:00", tz = "America/New_York"),
			as.POSIXct("2021-01-11 10:00:00", tz = "America/New_York")
		),
		4
	)
})

test_that("difftime_financial works (weekend start or end)", {
	sat <- as.POSIXct("2021-01-09 12:00:00", tz = "UTC")
	sun <- as.POSIXct("2021-01-10 12:00:00", tz = "UTC")
	tue <- as.POSIXct("2021-01-12 10:00:00", tz = "UTC")

	expect_warning(res <- difftime_financial(sat, tue), "from argument")
	expect_equal(res, 12)
	expect_equal(suppressWarnings(difftime_financial(sat, sun)), 0)
})

test_that("difftime_financial fails if to is on an earlier date than from", {
	from <- as.POSIXct("2021-01-06 10:00:00", tz = "UTC")
	to <- as.POSIXct("2021-01-04 10:00:00", tz = "UTC")
	expect_error(difftime_financial(from, to))
})
