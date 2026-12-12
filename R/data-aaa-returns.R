#' Adaptive Asset Allocation Returns
#'
#' @docType data 
#' @keywords data 
"aaa_returns"

#' Adaptive Asset Allocation Returns, Revised Proxies
#'
#' `aaa_returns` with some pre-ETF proxies replaced by series that track
#' each ETF more closely. `aaa_returns` is unchanged so the blog posts
#' still reproduce. Rows outside the replaced spans are identical.
#'
#' \describe{
#'   \item{Gold}{Before 2000-08-31: the LBMA gold price, from GoldPrice.com
#'     (\url{https://goldprice.com/gold-price-history}). From 2000-08-31
#'     until GLD's first return: COMEX gold futures (Yahoo's GC=F). Both
#'     less GLD's 0.40% expense ratio, instead of SGGDX, a fund of mostly
#'     gold mining stocks. Only returns are included, not the prices.}
#'   \item{International.Real.Estate}{From 1998-09 until 2004-09-09: Third
#'     Avenue Real Estate Value (TAREX). From 2004-09-10 until RWX's first
#'     return: Fidelity International Real Estate (FIREX). Both instead of
#'     XRFIX, a US REIT closed-end fund.}
#'   \item{Intermediate.Term.Treasury, Long.Term.Treasury}{Before IEF's
#'     and TLT's first returns (2002-07-31): constant-maturity par bonds
#'     of 8.5 and 25 years priced from FRED's Treasury yield curve, with
#'     roll-down, less the ETFs' 0.15% fee, instead of VFITX and VUSTX.}
#' }
#'
#' `data-raw/aaa_returns_revised.R` builds it.
#'
#' @docType data
#' @keywords data
"aaa_returns_revised"

.aaa_asset_table <- read.csv(text = "ETF,ETF Start,Fund,Fund Start
    Cash,                      SGOV, 2020-05,   BIL, 2007-05
    US Equity,                  VTI, 2001-05, VTSMX, 1992-04
    European Equity,            VGK, 2005-03, VEURX, 1990-06
    Japanese Equity,            EWJ, 1996-03, FJPNX, 1992-12
    Emerging Market Equity,     EEM, 2003-04, VEIEX, 1994-12
    US Real Estate,             ICF, 2001-02, VGSIX, 1996-05
    International Real Estate,  RWX, 2006-12, XRFIX, 1997-09
    Intermediate Term Treasury, IEF, 2002-07, VFITX, 1991-12
    Long Term Treasury,         TLT, 2002-07, VUSTX, 1986-12
    Commodities,                DBC, 2006-02, QRACX, 1997-03
    Gold,                       GLD, 2004-11, SGGDX, 1993-08",
    strip.white = TRUE, check.names = FALSE)

.create_aaa_returns <-
function(asset_table)
{
    getSymbols <- quantmod::getSymbols
    Ad <- quantmod::Ad
    Return.calculate <- PerformanceAnalytics::Return.calculate

    # ETF/Fund pairs
    assets <- data.frame(t(asset_table[-1, c(1, 3)]))

    splice_returns <-
    function(Ra, Rb)
    {
        # fills NA values in Ra with values from Rb
        R <- merge(Ra, Rb, join = "left")
        is_na <- is.na(R[, 1])
        R[is_na, 1] <- R[is_na, 2]

        colnames(R) <- NULL
        return(R[,1])
    }

    import_spliced_returns <-
    function(symbols, from = "1990-01-01")
    {
        symbols <- symbols[1:2]

        data_env <- new.env()
        getSymbols(symbols, from = from, env = data_env, src = "tiingo")

        # combine into xts object
        prices <- do.call(merge, lapply(data_env, Ad))

        # clean up column names
        colnames(prices) <- sub(".Adjusted", "", colnames(prices), fixed = TRUE)

        # order columns
        prices <- prices[, symbols]

        # calculate returns
        returns <- Return.calculate(prices)

        result <- splice_returns(returns[,1], returns[,2])

        return(result)
    }

    return_history <- do.call(merge, lapply(assets, import_spliced_returns))

    returns <- return_history

    # Replace missing returns with GSCI index from Yahoo Finance
    gsci <- Ad(getSymbols("^SPGSCI", from = "1990-01-01", src = "yahoo", auto.assign = FALSE))
    asset_col <- "Commodities"
    returns[, asset_col] <- splice_returns(returns[, asset_col], Return.calculate(gsci))

    # Replace missing returns with Russell Global Real Estate Securities Fund
    global_re <- Ad(getSymbols("RRESX", from = "1990-01-01", src = "tiingo", auto.assign = FALSE))
    asset_col <- "International.Real.Estate"
    returns[, asset_col] <- splice_returns(returns[, asset_col], Return.calculate(global_re))

    # Replace missing returns with Willshire Real Estate Securities index from FRED
    # Daily data start in 1996-01-31
    us_re <- getSymbols("WILLRESIND", from = "1996-01-31", src = "FRED", auto.assign = FALSE)
    asset_col <- "US.Real.Estate"
    returns[, asset_col] <- splice_returns(returns[, asset_col], Return.calculate(us_re))

    # Cash: DTB3 net of BIL's fee, then BIL, then SGOV
    returns <- na.omit(returns)["/2023"]
    bil <- Return.calculate(Ad(getSymbols("BIL", from = "2007-01-01", src = "tiingo", auto.assign = FALSE)))
    sgov <- Return.calculate(Ad(getSymbols("SGOV", from = "2020-01-01", src = "tiingo", auto.assign = FALSE)))
    tbill_rates <- getSymbols("DTB3", src = "FRED", auto.assign = FALSE)
    cash <- .cash_returns(index(returns), tbill_rates, bil, sgov)
    returns <- merge(Cash = cash, returns)

    attr(returns, "symbols") <- c(Cash = "SGOV", unlist(assets[1,]))
    returns
}

# Daily returns from T-bill discount rates in percent, like FRED's DTB3.
# The discount rate is converted to a bond-equivalent yield, and each
# date earns the yield in effect on the prior date, compounded over the
# calendar days between them. Rates are carried forward to dates without
# one. The first date has no prior date, so its return is NA.
.tbill_returns <-
function(rates,
         dates)
{
    d <- na.locf(rates) / 100
    bey <- 365 * d / (360 - 91 * d)  # 91-day bill

    bey <- na.locf(merge(bey, xts(, dates)))[dates]
    days <- c(NA, as.numeric(diff(as.Date(dates))))

    result <- (1 + lag(bey))^(days / 365) - 1
    colnames(result) <- NULL
    return(result)
}

# Daily cash returns on 'dates'. Before BIL's first return they come from
# the T-bill rates in 'rates' (like FRED's DTB3), less 'fee' a year so they
# are net of costs like the ETF returns. BIL's returns are used from its
# first return until 'sgov_start', and SGOV's from 'sgov_start' on. 'bil'
# and 'sgov' are xts objects of daily returns. SGOV started trading in
# May 2020; 'sgov_start' waits about a year after that. 'fee' is BIL's
# expense ratio.
.cash_returns <-
function(dates,
         rates,
         bil,
         sgov,
         sgov_start = as.Date("2021-06-01"),
         fee = 0.00135)
{
    dates <- as.Date(dates)
    sgov_start <- as.Date(sgov_start)

    prior <- index(rates)[index(rates) < dates[1L]]
    if (length(prior) < 1L) {
        stop("'rates' has no date before the first of 'dates'")
    }
    accrual_dates <- c(prior[length(prior)], dates)
    tbill <- coredata(.tbill_returns(rates, accrual_dates))[-1L]
    days <- as.numeric(diff(accrual_dates))
    tbill <- (1 + tbill) * (1 - fee)^(days / 365) - 1

    etf_return <- function(x) {
        x <- na.omit(x)
        r <- as.vector(coredata(merge(x, xts(, dates), join = "right"))[, 1L])
        list(start = index(x)[1L], returns = r)
    }
    b <- etf_return(bil)
    s <- etf_return(sgov)
    if (s$start > sgov_start) {
        stop("'sgov' starts after 'sgov_start'")
    }

    use_bil <- dates >= b$start & dates < sgov_start
    use_sgov <- dates >= sgov_start
    result <- tbill
    result[use_bil] <- b$returns[use_bil]
    result[use_sgov] <- s$returns[use_sgov]
    if (anyNA(result)) {
        stop("no cash return on ", format(dates[is.na(result)][1L]))
    }
    xts(result, dates)
}

#' Update the 'aaa_returns' data set
#'
#' This function takes the data set returned by `data(aaa_returns)` as input,
#' pulls data from the last date in `aaa_returns` to present, calculates
#' returns of the new data, and appends the new returns to the original data.
#'
#' @param aaa_returns The xts object returned by `data(aaa_returns)`
#' @param src Data source passed to `quantmod::getSymbols()`.
#'
#' @return The `aaa_returns` object with returns to the most current date.
#'
#' @author Joshua Ulrich
#'
update_aaa_returns <-
function(aaa_returns,
         src = "tiingo")
{
    symbols <- attr(aaa_returns, "symbols")
    from <- end(aaa_returns)
    data_env <- new.env()
    quantmod::getSymbols(symbols, env = data_env, from = from, src = src)
    do_returns <- function(price) {
        r <- PerformanceAnalytics::Return.calculate(quantmod::Ad(price))
        setNames(r, sub(".Adjusted", "", names(r), fixed = TRUE))
    }
    result <- do.call(merge, lapply(data_env, do_returns))[,symbols]
    colnames(result) <- make.names(names(symbols))
    result <- na.omit(result)
    rbind(aaa_returns, result)
}
