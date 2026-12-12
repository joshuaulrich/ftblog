# Build data/aaa_returns_revised.rda
#
# Run from the package root after data-raw/aaa_returns.R, with quantmod
# installed and access to Yahoo Finance.
#
# aaa_returns_revised is aaa_returns with some pre-ETF proxies replaced
# by series that track the ETF more closely. aaa_returns is left
# unchanged so the blog posts still reproduce. Each replacement covers
# only the dates named below; every other row is identical to
# aaa_returns.
#
# Gold: from the first GC=F return (2000-08-31) until GLD's first return,
# Yahoo's front-month COMEX gold futures less GLD's 0.40% a year expense
# ratio. Before that, back to the first date, the LBMA gold price from
# GoldPrice.com's price history (https://goldprice.com/gold-price-history),
# less the same fee. aaa_returns uses SGGDX (First Eagle Gold Fund) for
# all of it, which is mostly gold mining stocks: about 1.7 times GLD's
# volatility. The GoldPrice.com file isn't included here; download it
# and set the environment variable AAA_GOLD_CSV to its path. Only
# returns derived from it are saved. The LBMA price is set in London
# hours, before the 4pm ET close the other columns use; it's carried
# forward over UK holidays.
#
# International Real Estate: from FIREX's first return (2004-09-10) until
# RWX's first return, Fidelity International Real Estate. aaa_returns
# uses XRFIX there, the NAV of Cohen & Steers Total Return Realty, a US
# REIT closed-end fund. Before that, from TAREX's first return
# (1998-09), Third Avenue Real Estate Value: an active global real estate
# fund, the only one found with that history that wasn't mostly US REITs
# (beta 0.46 to US REITs in 1998-2004, vs 0.88 for XRFIX). XRFIX and
# RRESX remain before 1998-09.
#
# Intermediate and Long Term Treasury: before IEF's and TLT's first
# returns (2002-07-31), constant-maturity par bonds of 8.5 and 25 years,
# priced each day from FRED's Treasury constant-maturity yields (linear
# between the 5, 7, 10, 20 and 30 year points), with roll-down along the
# curve, less the ETFs' 0.15% a year fee. aaa_returns uses VFITX and
# VUSTX there, whose shorter durations give them about 0.70 and 0.89
# times the ETFs' volatility. The maturities match each ETF's volatility
# on the overlap from 2002-08.

library(xts)

end_date <- "2026-11-30"
fetch_to <- "2026-12-11"
gold_csv <- Sys.getenv("AAA_GOLD_CSV")
if (!nzchar(gold_csv) || !file.exists(gold_csv)) {
    stop("set AAA_GOLD_CSV to the GoldPrice.com gold price history CSV")
}

e <- new.env()
load("data/aaa_returns.rda", envir = e)
x <- e$aaa_returns
dates <- index(x)
days <- c(NA, as.numeric(diff(dates)))

# daily returns on 'dates' from adjusted prices carried forward to them
returns_on <- function(symbol) {
    p <- quantmod::getSymbols(symbol, src = "yahoo", from = "1990-01-01",
                              to = fetch_to, auto.assign = FALSE)
    p <- na.omit(quantmod::Ad(p))
    p <- na.locf(merge(p, xts(, dates)))[dates]
    xts(as.vector(coredata(p / lag(p) - 1)), dates)
}

# replace 'col' with 'r' from the first date 'r' has a return until the
# first date 'next_symbol' has one
splice <- function(x, col, r, next_symbol) {
    to <- index(na.omit(returns_on(next_symbol)))[1L]
    from <- index(na.omit(r))[1L]
    i <- dates >= from & dates < to
    stopifnot(!anyNA(r[i]))
    x[i, col] <- coredata(r[i])
    cat(col, ":", format(from), "to", format(to - 1), "\n")
    x
}

# Gold: GC=F less GLD's fee
gold <- returns_on("GC=F")
gold <- (1 + gold) * (1 - 0.0040)^(days / 365) - 1
x <- splice(x, "Gold", gold, "GLD")

# Gold before GC=F: LBMA price from GoldPrice.com less GLD's fee
gc_start <- index(na.omit(gold))[1L]
csv <- read.csv(gold_csv)
fix <- xts(csv[[2L]], as.Date(csv[[1L]]))
stopifnot(!anyNA(fix), all(fix > 0), !anyDuplicated(index(fix)))
i <- dates < gc_start
d <- c(max(index(fix)[index(fix) < dates[1L]]), dates[i])
p <- na.locf(merge(fix, xts(, d)))[d]
r <- as.vector(coredata(p / lag(p) - 1))[-1L]
r <- (1 + r) * (1 - 0.0040)^(as.numeric(diff(d)) / 365) - 1
stopifnot(!anyNA(r))
x[i, "Gold"] <- r
cat("Gold : LBMA price", format(dates[1L]), "to", format(max(dates[i])), "\n")

# International Real Estate: FIREX
x <- splice(x, "International.Real.Estate", returns_on("FIREX"), "RWX")
x <- splice(x, "International.Real.Estate", returns_on("TAREX"), "FIREX")

# Treasuries: synthetic constant-maturity par bonds from FRED yields
fred <- function(symbol) {
    quantmod::getSymbols(symbol, src = "FRED", auto.assign = FALSE)
}
curve <- merge(fred("DGS5"), fred("DGS7"), fred("DGS10"), fred("DGS20"),
               fred("DGS30")) / 100
# DGS30 wasn't published 2002-02 to 2006-02; use the 20-year yield then
curve[is.na(curve[, 5L]), 5L] <- curve[is.na(curve[, 5L]), 4L]
curve <- na.omit(curve)
points <- c(5, 7, 10, 20, 30)

yield_at <- function(m) {
    i <- findInterval(m, points)
    w <- (m - points[i]) / (points[i + 1L] - points[i])
    curve[, i] * (1 - w) + curve[, i + 1L] * w
}

# daily total return of a par bond of maturity 'm' on 'dates', less
# 'fee' a year; FRED's dates that 'dates' lacks are compounded through
synthetic_bond <- function(m, fee) {
    y <- yield_at(m)
    slope <- y - yield_at(m - 1)                  # per year of maturity
    y0 <- as.numeric(lag(y))
    y1 <- as.numeric(y)
    yrs <- c(NA, diff(as.numeric(index(y)))) / 365
    n <- 2 * m
    price <- y0 / y1 * (1 - (1 + y1 / 2)^(-n)) + (1 + y1 / 2)^(-n)
    duration <- (1 - (1 + y0 / 2)^(-n)) / y0
    rolldown <- duration * as.numeric(lag(slope)) * yrs
    r <- na.omit(xts(price - 1 + y0 * yrs + rolldown - fee * yrs, index(y)))
    stopifnot(start(r) < dates[1L])
    level <- cumprod(1 + r)
    level <- na.locf(merge(level, xts(, dates)))
    level <- level[index(level) >= max(index(r)[index(r) < dates[1L]])]
    r <- level / lag(level) - 1
    xts(as.vector(coredata(r[dates])), dates)
}
x <- splice(x, "Intermediate.Term.Treasury", synthetic_bond(8.5, 0.0015), "IEF")
x <- splice(x, "Long.Term.Treasury", synthetic_bond(25, 0.0015), "TLT")

# same checks as inst/tinytest/test-aaa_returns_revised.R
stopifnot(identical(colnames(x), colnames(e$aaa_returns)),
          identical(attr(x, "symbols"), attr(e$aaa_returns, "symbols")),
          !anyNA(x),
          anyDuplicated(.index(x)) == 0L,
          end(x) == as.Date(end_date))

aaa_returns_revised <- x
save(aaa_returns_revised, file = "data/aaa_returns_revised.rda")
