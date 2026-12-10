data("aaa_returns", package = "ftblog")

asset_names <- c("Cash", "US.Equity", "European.Equity", "Japanese.Equity",
                 "Emerging.Market.Equity", "US.Real.Estate",
                 "International.Real.Estate", "Intermediate.Term.Treasury",
                 "Long.Term.Treasury", "Commodities", "Gold")
tickers <- c("SGOV", "VTI", "VGK", "EWJ", "EEM", "ICF", "VNQI", "IEF", "TLT",
             "DBC", "GLD")

# columns and the 'symbols' attribute agree, with Cash first
expect_identical(colnames(aaa_returns), asset_names)
expect_identical(names(attr(aaa_returns, "symbols")), asset_names)
expect_identical(unname(attr(aaa_returns, "symbols")), tickers)

# complete and unique
expect_false(anyNA(aaa_returns))
expect_identical(anyDuplicated(.index(aaa_returns)), 0L)

# full history
expect_identical(index(aaa_returns)[1L], as.Date("1996-02-01"))
