# dispositionEffect 1.0.2

* Fixed a bug in `difftime_financial()`, whose results depended on the system
time zone. Market hours are now evaluated in the time zone of the transaction
datetimes. Results based on durations (`method = "duration"` or `"all"`, and
`time_threshold`) may change on systems whose time zone differs from that of
the data.

* `disposition_summary()` now also returns the number of observations (`N`),
as an additional last row (#38).

* `difftime_financial()` is now several times faster (#36).

* `closest_market_price()` is now several times faster, and no longer returns
wrong prices when the market prices are not sorted by datetime (#44).

* Fixed a bug in `portfolio_compute()`, which mixed up the time series columns
of assets with similar names, such as `B` and `AB`, when requested together
through `assets_time_series_DE` (#45).

* Fixed a bug in `evaluate_portfolio()`, which returned a wrong value when a
held asset had no market price or had duplicated prices. This could assign
gains and losses to the wrong group with `portfolio_driven_DE = TRUE` (#46).


# dispositionEffect 1.0.1

* Minor bug fix.


# dispositionEffect 1.0.0

* First release.
