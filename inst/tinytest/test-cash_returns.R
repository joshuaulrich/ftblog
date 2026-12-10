cash_returns <- ftblog:::.cash_returns
tbill_returns <- ftblog:::.tbill_returns

days <- seq(as.Date("2020-12-31"), as.Date("2022-01-31"), by = "day")
dates <- days[!(format(days, "%u") %in% c("6", "7"))][-1L]
rates <- xts(rep(5, length(days)), days)
bil_dates <- dates[dates >= as.Date("2021-03-01")]
bil <- xts(rep(0.0001, length(bil_dates)), bil_dates)
sgov <- xts(rep(0.0002, length(dates)), dates)
sgov_start <- as.Date("2021-06-01")

r <- cash_returns(dates, rates, bil, sgov, sgov_start, fee = 0.001)

# returns are on 'dates'
expect_equal(as.numeric(index(r)), as.numeric(dates))

# T-bill returns before BIL, net of the fee
pre <- dates < as.Date("2021-03-01")
gross <- tbill_returns(rates, c(as.Date("2020-12-31"), dates))[-1L]
d <- as.numeric(diff(c(as.Date("2020-12-31"), dates)))
expect_equal(as.numeric(r[pre]),
             ((1 + as.numeric(gross)) * (1 - 0.001)^(d / 365) - 1)[pre])

# a year of T-bill returns is the bond-equivalent yield less the fee
year <- seq(as.Date("2021-01-01"), as.Date("2022-01-01"), by = "day")
late <- xts(0.0001, as.Date("2023-01-03"))
r_year <- cash_returns(year[-1L], xts(rep(5, length(year)), year),
                       late, late, as.Date("2023-01-03"), fee = 0.001)
bey <- 365 * 0.05 / (360 - 91 * 0.05)
expect_equal(prod(1 + as.numeric(r_year)), (1 + bey) * (1 - 0.001))

# BIL from its first return until 'sgov_start', SGOV after
use_bil <- !pre & dates < sgov_start
expect_true(all(as.numeric(r[use_bil]) == 0.0001))
expect_true(all(as.numeric(r[dates >= sgov_start]) == 0.0002))

# leading NA from Return.calculate() doesn't count as BIL's first return
bil_na <- rbind(xts(NA_real_, as.Date("2021-02-26")), bil)
expect_equal(cash_returns(dates, rates, bil_na, sgov, sgov_start, 0.001), r)

# a missing ETF return is an error, not a silent gap
expect_error(cash_returns(dates, rates, bil[-10L], sgov, sgov_start),
             "no cash return")
expect_error(cash_returns(dates, rates, bil, sgov[-200L], sgov_start),
             "no cash return")

# SGOV must have started by 'sgov_start'
expect_error(cash_returns(dates, rates, bil, sgov["2021-07/"], sgov_start),
             "starts after")

# T-bill rates must start before 'dates'
expect_error(cash_returns(dates, rates["2021-02/"], bil, sgov, sgov_start),
             "no date before")
