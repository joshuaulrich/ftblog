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
# ratio. aaa_returns uses SGGDX (First Eagle Gold Fund) there, which is
# mostly gold mining stocks: about 1.7 times GLD's volatility. SGGDX
# remains before 2000-08.
#
# International Real Estate: from FIREX's first return (2004-09-10) until
# RWX's first return, Fidelity International Real Estate. aaa_returns
# uses XRFIX there, the NAV of Cohen & Steers Total Return Realty, a US
# REIT closed-end fund. XRFIX remains before 2004-09.

library(xts)

end_date <- "2026-11-30"
fetch_to <- "2026-12-11"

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

# International Real Estate: FIREX
x <- splice(x, "International.Real.Estate", returns_on("FIREX"), "RWX")

# same checks as inst/tinytest/test-aaa_returns_revised.R
stopifnot(identical(colnames(x), colnames(e$aaa_returns)),
          identical(attr(x, "symbols"), attr(e$aaa_returns, "symbols")),
          !anyNA(x),
          anyDuplicated(.index(x)) == 0L,
          end(x) == as.Date(end_date))

aaa_returns_revised <- x
save(aaa_returns_revised, file = "data/aaa_returns_revised.rda")
