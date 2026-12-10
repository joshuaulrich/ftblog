# Rebuild data/aaa_returns.rda
#
# Run from the package root with the current ftblog installed and a
# tiingo API key set for quantmod.
#
# aaa_returns_2023.rda is the base data through 2023-12-29, built by
# .create_aaa_returns() and taken unchanged from commit 2d7d24f. It's
# kept because the fund history it uses can't be downloaded again
# unchanged (adjusted prices are revised), so the base can't be rebuilt
# exactly.
#
# International Real Estate uses RWX through 'rwx_end' and VNQI after.
# RWX traded too thinly.
#
# Cash is recomputed with .cash_returns(): DTB3 net of BIL's expense
# ratio before BIL's first return, BIL until 2021-06, then SGOV.
# The base used SHV from 2007 and, before that, DTB3
# accrued at (1 + rate)^(1/360) per trading day (about 70% of the
# yield). This also needs FRED access.

library(xts)

end_date <- "2026-11-30"
rwx_end <- "2025-07-31"

e <- new.env()
load("data-raw/aaa_returns_2023.rda", envir = e)
x <- e$aaa_returns

# Cash: DTB3 net of BIL's fee, then BIL, then SGOV
etf_returns <- function(symbol) {
    p <- quantmod::getSymbols(symbol, from = "2007-01-01", src = "tiingo",
                              auto.assign = FALSE)
    PerformanceAnalytics::Return.calculate(quantmod::Ad(p))
}
bil <- etf_returns("BIL")
sgov <- etf_returns("SGOV")
dtb3 <- quantmod::getSymbols("DTB3", src = "FRED", auto.assign = FALSE)

old_cash <- x[, "Cash"]
x[, "Cash"] <- coredata(ftblog:::.cash_returns(index(x), dtb3, bil, sgov))
syms <- attr(x, "symbols")
syms["Cash"] <- "SGOV"
attr(x, "symbols") <- syms

annualized <- function(r) round(prod(1 + r)^(252 / NROW(r)) - 1, 4)
periods <- c("/2007-05", "2007-06/2021-05", "2021-06/")
cat("Cash annualized by period (old, new):\n")
for (p in periods) {
    cat(" ", p, annualized(old_cash[p]), annualized(x[p, "Cash"]), "\n")
}
base <- x

# RWX through 'rwx_end'
x <- ftblog::update_aaa_returns(x)
x <- x[paste0("/", rwx_end)]

# VNQI after 'rwx_end'
syms <- attr(x, "symbols")
syms["International.Real.Estate"] <- "VNQI"
attr(x, "symbols") <- syms
x <- ftblog::update_aaa_returns(x)
x <- x[paste0("/", end_date)]

# same checks as inst/tinytest/test-aaa_returns.R
asset_names <- c("Cash", "US.Equity", "European.Equity", "Japanese.Equity",
                 "Emerging.Market.Equity", "US.Real.Estate",
                 "International.Real.Estate", "Intermediate.Term.Treasury",
                 "Long.Term.Treasury", "Commodities", "Gold")
stopifnot(identical(colnames(x), asset_names),
          identical(names(attr(x, "symbols")), asset_names),
          !anyNA(x),
          anyDuplicated(.index(x)) == 0L,
          end(x) == as.Date(end_date))

# rows through 2023 match the base with the new Cash
stopifnot(isTRUE(all.equal(x[index(base)], base, check.attributes = FALSE)))

aaa_returns <- x
save(aaa_returns, file = "data/aaa_returns.rda")
