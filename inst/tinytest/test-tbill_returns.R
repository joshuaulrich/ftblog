tbill_returns <- ftblog:::.tbill_returns

bey <- function(rate) {
    d <- rate / 100
    365 * d / (360 - 91 * d)
}

# a constant rate over one year compounds to its bond-equivalent yield
days <- seq(as.Date("2023-01-01"), as.Date("2024-01-01"), by = "day")
rates <- xts(rep(5, length(days)), days)
weekdays_only <- days[!(format(days, "%u") %in% c("6", "7"))]
dates <- c(as.Date("2023-01-01"), weekdays_only)
r <- tbill_returns(rates, dates)
expect_true(is.na(r[1]))
expect_equal(prod(1 + coredata(r[-1])) - 1, bey(5))

# a Friday to Monday gap earns 3 days
fri_mon <- as.Date(c("2023-01-06", "2023-01-09"))
r <- tbill_returns(rates, fri_mon)
expect_equal(as.numeric(r[2]), (1 + bey(5))^(3 / 365) - 1)

# each date earns the prior date's rate
mon_wed <- as.Date(c("2023-01-09", "2023-01-10", "2023-01-11"))
rates <- xts(c(4, 8, 2), mon_wed)
r <- tbill_returns(rates, mon_wed)
expect_equal(as.numeric(r[2]), (1 + bey(4))^(1 / 365) - 1)
expect_equal(as.numeric(r[3]), (1 + bey(8))^(1 / 365) - 1)

# missing rates are carried forward, including FRED's NA holidays
rates <- xts(c(4, NA, 8), mon_wed)
r <- tbill_returns(rates, mon_wed)
expect_equal(as.numeric(r[3]), (1 + bey(4))^(1 / 365) - 1)

# dates without a rate use the last rate before them
rates <- xts(4, as.Date("2023-01-06"))
r <- tbill_returns(rates, mon_wed)
expect_equal(as.numeric(r[2]), (1 + bey(4))^(1 / 365) - 1)

# returns are on 'dates'
expect_equal(as.numeric(index(r)), as.numeric(mon_wed))
