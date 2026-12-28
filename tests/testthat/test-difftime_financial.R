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
