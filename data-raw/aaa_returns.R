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
# RWX traded too thinly for the position sizes in the live account.

library(xts)

end_date <- "2026-11-30"
rwx_end <- "2025-07-31"

e <- new.env()
load("data-raw/aaa_returns_2023.rda", envir = e)
x <- e$aaa_returns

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

# the base rows are unchanged
base <- e$aaa_returns
stopifnot(isTRUE(all.equal(x[index(base)], base, check.attributes = FALSE)))

aaa_returns <- x
save(aaa_returns, file = "data/aaa_returns.rda")
