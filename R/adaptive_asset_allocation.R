# vim: tabstop=4 shiftwidth=4 expandtab
#
#  ftblog: FOSS Trading Blog
#
#  Copyright (C) 2024 Joshua M. Ulrich
#
#  This program is free software: you can redistribute it and/or modify
#  it under the terms of the GNU General Public License as published by
#  the Free Software Foundation, either version 2 of the License, or
#  (at your option) any later version.
#
#  This program is distributed in the hope that it will be useful,
#  but WITHOUT ANY WARRANTY; without even the implied warranty of
#  MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
#  GNU General Public License for more details.
#
#  You should have received a copy of the GNU General Public License
#  along with this program.  If not, see <http://www.gnu.org/licenses/>.
#

#' Estimate portfolio weights
#'
#' These functions estimate weights for various portfolio specifications.
#'
#' \describe{
#'   \item{`portf_wts_efficient`}{estimates the mean-variance efficient
#'     portfolio weights using [tseries::portfolio.optim()].
#'   }
#'   \item{`portf_wts_min_var`}{estimates the Global Minimum Variance portfolio
#'     weights using [FRAPO::PGMV()].
#'   }
#'   \item{`portf_wts_equal_risk`}{estimates the Equal Risk Contribution
#'     portfolio weights using [FRAPO::PERC()].
#'   }
#' }
#'
#' See the documentation for each portfolio weight estimation function for
#' details on how they work.
#'
#' @param returns An xts object containing returns for two or more assets.
#' @param n_days_vol Number of days to use in the covariance matrix calculation.
#'
#' @return An xts object containing weights for each asset in `returns`.
#'
#' @author Joshua Ulrich
#'
#' @rdname portfolio_weights
#'
portf_wts_efficient <-
function(returns,
         n_days_vol = 20)
{
    if (!requireNamespace("tseries", quietly = TRUE)) {
        stop("please install the tseries package")
    }
    # the covariance matrix is the correlation using all returns, but
    # the volatility of the past 'n_days_vol'
    vol_returns <- last(returns, n_days_vol)
    sigma <- cov(vol_returns)

    Ra <- as.matrix(returns)
    efficient_portf <- tseries::portfolio.optim(x = Ra, covmat = sigma)
    weights <- round(efficient_portf$pw, 7)

    return(weights)
}

#' @rdname portfolio_weights
portf_wts_min_var <-
function(returns,
         n_days_vol = 20)
{
    if (!requireNamespace("FRAPO", quietly = TRUE)) {
        stop("please install the FRAPO package")
    }
    vol_returns <- last(returns, n_days_vol)

    capture.output({  # this optimization function is chatty
        min_var_portf <- FRAPO::PGMV(vol_returns, percentage = FALSE)
    })

    return(FRAPO::Weights(min_var_portf))
}

#' @rdname portfolio_weights
portf_wts_equal_risk <-
function(returns,
         n_days_vol = 60)
{
    if (!requireNamespace("FRAPO", quietly = TRUE)) {
        stop("please install the FRAPO package")
    }
    n_day_returns <- last(returns, n_days_vol)
    sigma <- cov(n_day_returns)

    capture.output({  # this optimization function is chatty
        optim_portf <- FRAPO::PERC(sigma, percentage = FALSE)
    })

    return(FRAPO::Weights(optim_portf))
}

#' Calculate portfolio returns
#'
#' These functions calculate returns for various portfolio specifications. They
#' calculate portfolio weights at the end of each month and apply those weights
#' to the following month.
#'
#' These function use `n_days` of returns to estimate the asset weights,
#' and `n_days_vol` to calculate the covariance matrix. Functions with a
#' `n_assets` argument will only include up to that number of assets in
#' the portfolio.
#'
#' \describe{
#'   \item{`portf_return_equal_risk`}{uses [FRAPO::PERC()] to calculate
#'     the Equal Risk Contribution portfolio return using all assets.
#'   }
#'   \item{`portf_return_momo`}{calculates the equal weight portfolio of
#'     the `n_assets` with the highest momentum over the past `n_days`.
#'   }
#'   \item{`portf_return_momo_equal_risk`}{calculates the Equal Risk
#'     Contribution portfolio return using only the `n_assets` with the
#'     highest momentum over the last `n_days`.
#'   }
#'   \item{`portf_return_momo_efficient`}{uses [tseries::portfolio.optim()]
#'     to calculate the mean-variance efficient portfolio return using the
#'     `n_assets` with the highest momentum over the last `n_days`.
#'   }
#'   \item{`portf_return_momo_min_var`}{uses [FRAPO::PGMV()] to calculate
#'     to calculate the Global Minimum Variance portfolio return using the
#'     `n_assets` with the highest momentum over the last `n_days`.
#'   }
#' }
#'
#' The `momo_type` argument can be one of the following values:
#' \describe{
#'   \item{relative}{use the top `n_assets` with the highest momentum.
#'   }
#'   \item{positive}{use the top `n_assets` with the highest _positive_
#'     momentum. Assets with negative momentum are excluded.
#'   }
#'   \item{above average}{use the top `n_assets` with the highest above-average
#'     momentum. Assets with below average momentum are excluded.
#'   }
#'   \item{sharpe}{use the top `n_assets` with the highest _positive_ ratio
#'     of mean daily return to its standard deviation over the past
#'     `n_days`. Assets with a ratio of zero or less are excluded.
#'   }
#' }
#'
#' @param returns An xts object containing returns for two or more assets.
#' @param n_assets Number of highest momentum assets in the portfolio.
#' @param n_days Number of days of returns to use in the portfolio estimation.
#' @param n_days_vol Number of days to use in the covariance matrix calculation.
#' @param momo_type Type of momentum to use. See Details.
#'
#' @return An xts object containing the portfolio return for each day in
#'     `returns`.
#'
#' @author Joshua Ulrich
#'
#' @rdname portfolio_returns
#'
portf_return_equal_risk <-
function(returns,
         n_days = 120,
         n_days_vol = 60)
{
    wts_fun <- function(r) portf_wts_equal_risk(r, n_days_vol)

    weights <- .month_end_weights(returns, n_days, wts_fun)
    return(.weights_to_return(returns, weights, "R_eq_risk"))
}

#' @rdname portfolio_returns
portf_return_momo_equal_risk <-
function(returns,
         n_assets = 5,
         n_days = 120,
         n_days_vol = 60,
         momo_type = c("relative", "positive", "above average", "sharpe"))
{
    momo_type <- match.arg(momo_type)
    optim_fun <- function(r) portf_wts_equal_risk(r, n_days_vol)
    wts_fun <- function(r) .momo_weights(r, n_assets, momo_type, optim_fun)

    weights <- .month_end_weights(returns, n_days, wts_fun)
    return(.weights_to_return(returns, weights, "R_momo_eq_risk"))
}

#' @rdname portfolio_returns
portf_return_momo <-
function(returns,
         n_assets = 5,
         n_days = 120,
         momo_type = c("relative", "positive", "above average", "sharpe"))
{
    momo_type <- match.arg(momo_type)
    # equal weight the top 'n_assets'; note this uses 1 / n_assets even
    # when fewer than 'n_assets' meet the 'momo_type' criteria
    equal_fun <- function(r) rep(1 / n_assets, ncol(r))
    wts_fun <- function(r) {
        .momo_weights(r, n_assets, momo_type, equal_fun, min_assets = 1L)
    }

    weights <- .month_end_weights(returns, n_days, wts_fun)
    return(.weights_to_return(returns, weights, "R_momo"))
}

#' @rdname portfolio_returns
portf_return_momo_min_var <-
function(returns,
         n_assets = 5,
         n_days = 120,
         n_days_vol = 60,
         momo_type = c("relative", "positive", "above average", "sharpe"))
{
    momo_type <- match.arg(momo_type)
    optim_fun <- function(r) portf_wts_min_var(r, n_days_vol)
    wts_fun <- function(r) .momo_weights(r, n_assets, momo_type, optim_fun)

    weights <- .month_end_weights(returns, n_days, wts_fun)
    return(.weights_to_return(returns, weights, "R_momo_min_var"))
}

#' @rdname portfolio_returns
portf_return_momo_efficient <-
function(returns,
         n_assets = 5,
         n_days = 120,
         n_days_vol = 60,
         momo_type = c("relative", "positive", "above average", "sharpe"))
{
    momo_type <- match.arg(momo_type)
    optim_fun <- function(r) portf_wts_efficient(r, n_days_vol)
    wts_fun <- function(r) .momo_weights(r, n_assets, momo_type, optim_fun)

    weights <- .month_end_weights(returns, n_days, wts_fun)
    return(.weights_to_return(returns, weights, "R_momo_efficient"))
}

# Estimate weights at each month-end after the first 'n_days' rows.
# 'wts_fun' takes the prior 'n_days' + 1 rows of 'returns' and returns a
# weight for each column. All other rows are NA.
.month_end_weights <-
function(returns,
         n_days,
         wts_fun)
{
    month_end_i <- endpoints(returns, "months")       # rebalance monthly
    month_end_i <- month_end_i[month_end_i > n_days]  # skip 'n_days'
    weights <- returns * NA                           # pre-allocate

    # calculate portfolio weights using the prior 'n_days'
    for (i in month_end_i) {
        weights[i, ] <- wts_fun(returns[(i - n_days):i, ])
    }

    return(weights)
}

# Apply each set of month-end weights to the following month's returns.
# The un-lagged final weights are kept as the 'last_weights' attribute.
.weights_to_return <-
function(returns,
         weights,
         name)
{
    last_weights <- last(weights)
    weights <- lag(weights)      # use prior month-end weights
    weights <- na.locf(weights)  # fill weights for all days

    Rp <- xts(rowSums(returns * weights), index(returns),
              weights = weights, last_weights = last_weights)
    colnames(Rp) <- name
    return(Rp)
}

# Weights for the top 'n_assets' by 'momo_type' momentum over
# 'n_day_returns'. 'wts_fun' takes the returns of the top columns and
# returns their weights. All weights are zero when fewer than
# 'min_assets' columns meet the 'momo_type' criteria.
.momo_weights <-
function(n_day_returns,
         n_assets,
         momo_type,
         wts_fun,
         min_assets = 2L)
{
    top_cols <- .find_top_momo_columns(n_day_returns, n_assets, momo_type)

    weights <- numeric(ncol(n_day_returns))
    if (length(top_cols) >= min_assets) {
        weights[top_cols] <- wts_fun(n_day_returns[, top_cols])
    }

    return(weights)
}

.find_top_momo_columns <-
function(returns,
         n_assets = 5,
         type = c("relative", "positive", "above average", "sharpe"))
{
    type <- match.arg(type)

    if (type == "sharpe") {
        momo <- apply(returns, 2, function(x) { mean(x) / sd(x) })
    } else {
        momo <- apply(1+returns, 2, prod) - 1
    }

    include_cols <- switch(type,
                           "relative"      = rep(TRUE, length(momo)),
                           "positive"      = momo > 0,
                           "above average" = momo > mean(momo, na.rm = TRUE),
                           "sharpe"        = momo > 0)

    which_cols <- which(include_cols)

    if (length(which_cols) > 0) {
        # at least 1 column meets the 'type' criteria
        # rank returns from highest to lowest
        momo_rank <- order(momo, decreasing = TRUE)
        # which columns have the highest rank and meet the 'type' criteria?
        top_cols <- momo_rank[momo_rank %in% which_cols]
        # keep the top 'n_assets'
        top_cols <- head(top_cols, n_assets)
    } else {
        top_cols <- integer()
    }

    return(top_cols)
}
