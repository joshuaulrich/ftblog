# vim: tabstop=4 shiftwidth=4 expandtab
#
# Behavior tests for the portf_return_* functions. These use small
# synthetic data where the rebalance rows and momentum rankings are known
# by construction, so the expected weights and returns can be written down
# directly.

### toy data ##########################################################
#
# 152 calendar days, 2024-01-01 through 2024-05-31, so the month-end rows
# are 31, 60, 91, 121, and 152. Each asset has a constant daily drift
# within each regime plus a small sinusoid, so covariance matrices are
# well-conditioned. The drifts dominate, so the momentum rankings of each
# (n_days + 1)-row estimation window are:
#
#   month-end  window    relative   positive   above average   sharpe
#          60   20:60    A B D C    A B D      A B             A B D
#          91   51:91    C B D A    C B D      C B             C B D
#         121   81:121   C D B A    C          C               C
#         152  112:152   C D B A    C          C               C
#
# The Sharpe ranking matches total return here, so a separate section
# below checks a case where they differ.

n_obs <- 152L
idx <- as.Date("2024-01-01") + seq_len(n_obs) - 1L
t_obs <- seq_len(n_obs)
regime <- 1L + (t_obs > 60L) + (t_obs > 91L)
drift <- rbind(c( 0.002,  0.001, -0.001,  0.0005),
               c(-0.002,  0.001,  0.003,  0.0005),
               c(-0.002, -0.001,  0.003, -0.0005))[regime, ]
noise <- 0.002 * sin(outer(t_obs, 2 * pi / c(5, 7, 11, 13)))
x <- xts(drift + noise, idx)
colnames(x) <- c("A", "B", "C", "D")

n_days <- 40L
n_days_vol <- 20L
month_ends <- c(60L, 91L, 121L, 152L)  # month-end rows > n_days

# top columns, in decreasing momentum order, for n_assets = 3
top3 <- list(
    "relative"      = list(c(1L, 2L, 4L), c(3L, 2L, 4L),
                           c(3L, 4L, 2L), c(3L, 4L, 2L)),
    "positive"      = list(c(1L, 2L, 4L), c(3L, 2L, 4L), 3L, 3L),
    "above average" = list(c(1L, 2L), c(3L, 2L), 3L, 3L),
    "sharpe"        = list(c(1L, 2L, 4L), c(3L, 2L, 4L), 3L, 3L))


### helpers ###########################################################

# returns used to estimate weights on month-end row 'i'
est_window <-
function(i, cols = seq_len(ncol(x)))
{
    x[(i - n_days):i, cols]
}

# weights estimated on a month-end row apply from the next row through the
# following month-end row; rows before the first rebalance are NA
daily_weights <-
function(rebal_wts)
{
    w <- matrix(NA_real_, n_obs, ncol(x))
    stops <- c(month_ends[-1L], n_obs)
    for (j in seq_along(month_ends)) {
        from <- month_ends[j] + 1L
        if (from > n_obs) {
            next
        }
        rows <- from:stops[j]
        w[rows, ] <- rep(rebal_wts[j, ], each = length(rows))
    }
    w
}

# 'rebal_wts' has one row of weights per element of 'month_ends'
check_portf_return <-
function(r, rebal_wts, name, info)
{
    w_exp <- daily_weights(rebal_wts)

    expect_true(is.xts(r), info = info)
    expect_identical(colnames(r), name, info = info)
    expect_identical(index(r), index(x), info = info)
    expect_equal(unname(coredata(attr(r, "weights"))), w_exp, info = info)
    expect_equal(as.vector(coredata(attr(r, "last_weights"))),
                 rebal_wts[nrow(rebal_wts), ], info = info)
    expect_equal(as.vector(coredata(r)),
                 rowSums(coredata(x) * w_exp), info = info)
}


### portf_return_momo #################################################

for (type in names(top3)) {
    # unscaled: 2 or more qualifying assets share 100% equally, and fewer
    # than 2 means all weights are zero
    rebal <- t(vapply(top3[[type]], function(cols) {
        w <- numeric(ncol(x))
        if (length(cols) >= 2L) {
            w[cols] <- 1 / length(cols)
        }
        w
    }, numeric(ncol(x))))

    r <- portf_return_momo(x, n_assets = 3, n_days = n_days, momo_type = type)
    check_portf_return(r, rebal, "R_momo", info = paste("momo:", type))

    # scaled: each qualifying asset gets 1 / n_assets
    rebal <- t(vapply(top3[[type]], function(cols) {
        w <- numeric(ncol(x))
        w[cols] <- 1 / 3
        w
    }, numeric(ncol(x))))

    r <- portf_return_momo(x, n_assets = 3, n_days = n_days, momo_type = type,
                           scale_exposure = TRUE)
    check_portf_return(r, rebal, "R_momo",
                       info = paste("momo scaled:", type))
}

# default momo_type is "relative"
expect_identical(portf_return_momo(x, n_assets = 3, n_days = n_days),
                 portf_return_momo(x, n_assets = 3, n_days = n_days,
                                   momo_type = "relative"))

# default scale_exposure is FALSE
expect_identical(portf_return_momo(x, n_assets = 3, n_days = n_days,
                                   momo_type = "positive"),
                 portf_return_momo(x, n_assets = 3, n_days = n_days,
                                   momo_type = "positive",
                                   scale_exposure = FALSE))

# a single qualifying asset is held at 1 / n_assets when scaled, and not
# held at all when unscaled
r <- portf_return_momo(x, n_assets = 3, n_days = n_days,
                       momo_type = "positive", scale_exposure = TRUE)
expect_equal(as.vector(coredata(attr(r, "last_weights"))), c(0, 0, 1/3, 0))
r <- portf_return_momo(x, n_assets = 3, n_days = n_days,
                       momo_type = "positive")
expect_equal(as.vector(coredata(attr(r, "last_weights"))), c(0, 0, 0, 0))


### momo + optimizer variants #########################################

optim_specs <- list(
    list(fun = portf_return_momo_equal_risk, wts = portf_wts_equal_risk,
         pkg = "FRAPO", name = "R_momo_eq_risk"),
    list(fun = portf_return_momo_min_var, wts = portf_wts_min_var,
         pkg = "FRAPO", name = "R_momo_min_var"),
    list(fun = portf_return_momo_efficient, wts = portf_wts_efficient,
         pkg = "tseries", name = "R_momo_efficient"))

for (spec in optim_specs) {
    if (!requireNamespace(spec$pkg, quietly = TRUE)) {
        next
    }
    for (type in names(top3)) {
        # unscaled: fewer than 2 qualifying assets means all weights are zero
        rebal <- t(vapply(seq_along(month_ends), function(j) {
            cols <- top3[[type]][[j]]
            w <- numeric(ncol(x))
            if (length(cols) >= 2L) {
                w[cols] <- spec$wts(est_window(month_ends[j], cols), n_days_vol)
            }
            w
        }, numeric(ncol(x))))

        r <- spec$fun(x, n_assets = 3, n_days = n_days,
                      n_days_vol = n_days_vol, momo_type = type)
        check_portf_return(r, rebal, spec$name,
                           info = paste0(spec$name, ": ", type))

        # scaled: the optimizer weights of 'k' qualifying assets sum to
        # k / n_assets, and a single qualifying asset gets 1 / n_assets
        rebal <- t(vapply(seq_along(month_ends), function(j) {
            cols <- top3[[type]][[j]]
            w <- numeric(ncol(x))
            if (length(cols) >= 2L) {
                w[cols] <- spec$wts(est_window(month_ends[j], cols), n_days_vol)
                w <- w * length(cols) / 3
            } else if (length(cols) == 1L) {
                w[cols] <- 1 / 3
            }
            w
        }, numeric(ncol(x))))

        r <- spec$fun(x, n_assets = 3, n_days = n_days,
                      n_days_vol = n_days_vol, momo_type = type,
                      scale_exposure = TRUE)
        check_portf_return(r, rebal, spec$name,
                           info = paste0(spec$name, " scaled: ", type))
    }
}


### exposure by number of qualifying assets ##########################
#
# Total weight held after each rebalance, for n_assets = 3. The number of
# qualifying assets at each month-end is in the table at the top. These
# don't depend on the weighting scheme, so portf_return_momo is enough.

exposure <- list(
    #                  unscaled         scaled
    "relative"      = list(c(1, 1, 1, 1), c(1,   1,   1,   1)),
    "positive"      = list(c(1, 1, 0, 0), c(1,   1,   1/3, 1/3)),
    "above average" = list(c(1, 1, 0, 0), c(2/3, 2/3, 1/3, 1/3)),
    "sharpe"        = list(c(1, 1, 0, 0), c(1,   1,   1/3, 1/3)))

# weights from the first 3 month-ends are held on the following row; the
# last month-end's weights are only in 'last_weights'
held_exposure <-
function(r)
{
    w <- coredata(attr(r, "weights"))
    held <- rowSums(w)[month_ends[-length(month_ends)] + 1L]
    unname(c(held, sum(attr(r, "last_weights"))))
}

for (type in names(exposure)) {
    r <- portf_return_momo(x, n_assets = 3, n_days = n_days,
                           momo_type = type)
    expect_equal(held_exposure(r), exposure[[type]][[1L]],
                 info = paste("exposure:", type))

    r <- portf_return_momo(x, n_assets = 3, n_days = n_days,
                           momo_type = type, scale_exposure = TRUE)
    expect_equal(held_exposure(r), exposure[[type]][[2L]],
                 info = paste("exposure scaled:", type))
}

# n_assets larger than the number of columns: all 4 qualify, so scaled
# exposure is 4 / 5
r <- portf_return_momo(x, n_assets = 5, n_days = n_days,
                       scale_exposure = TRUE)
expect_equal(held_exposure(r), rep(4/5, 4L))
r <- portf_return_momo(x, n_assets = 5, n_days = n_days)
expect_equal(held_exposure(r), rep(1, 4L))

# n_assets = 1 holds the single top asset with or without scaling
r <- portf_return_momo(x, n_assets = 1, n_days = n_days)
expect_equal(held_exposure(r), rep(1, 4L))
if (requireNamespace("FRAPO", quietly = TRUE)) {
    r <- portf_return_momo_equal_risk(x, n_assets = 1, n_days = n_days,
                                      n_days_vol = n_days_vol)
    expect_equal(held_exposure(r), rep(1, 4L))
}


### portf_return_equal_risk ###########################################

if (requireNamespace("FRAPO", quietly = TRUE)) {
    rebal <- t(vapply(month_ends, function(i) {
        unname(portf_wts_equal_risk(est_window(i), n_days_vol))
    }, numeric(ncol(x))))

    r <- portf_return_equal_risk(x, n_days = n_days, n_days_vol = n_days_vol)
    check_portf_return(r, rebal, "R_eq_risk", info = "equal_risk")
}


### estimation window bounds ##########################################
#
# The month-end row 60 window must be rows 20:60. Momentum is then
# X = 0.3, Y = 0.2, Z = 0.1, so the top 2 are X and Y. Each off-by-one
# error picks a different pair:
#   include row 19:  X = -0.35, top Y Z
#   exclude row 20:  X = 0,     top Y Z
#   exclude row 60:  Y = 0,     top X Z
#   include row 61:  Y = -0.4,  top X Z

spikes <- xts(matrix(0, n_obs, 3L), idx)
colnames(spikes) <- c("X", "Y", "Z")
spikes[19L, "X"] <- -0.5
spikes[20L, "X"] <-  0.3
spikes[40L, "Z"] <-  0.1
spikes[60L, "Y"] <-  0.2
spikes[61L, "Y"] <- -0.5

r <- portf_return_momo(spikes, n_assets = 2, n_days = n_days)
expect_equal(unname(coredata(attr(r, "weights"))[61L, ]), c(0.5, 0.5, 0))


### sharpe ranks by mean / sd, not total return ######################
#
# Over rows 20:60, X alternates +3% and -2% (total return 0.24, Sharpe
# 0.22) and Y alternates 0.11% and 0.09% (total return 0.04, Sharpe 9.9).

even <- t_obs %% 2L == 0L
xy <- xts(cbind(X = ifelse(even, 0.03, -0.02),
                Y = 0.001 + ifelse(even, 0.0001, -0.0001)), idx)

r <- portf_return_momo(xy, n_assets = 1, n_days = n_days,
                       momo_type = "relative")
expect_equal(unname(coredata(attr(r, "weights"))[61L, ]), c(1, 0))
r <- portf_return_momo(xy, n_assets = 1, n_days = n_days,
                       momo_type = "sharpe")
expect_equal(unname(coredata(attr(r, "weights"))[61L, ]), c(0, 1))


### first rebalance must be after 'n_days' rows #######################

first_valid <- function(r) which(!is.na(coredata(r)))[1L]

# month-end row 60 > 59, so weights apply from row 61
expect_identical(first_valid(portf_return_momo(x, 3, n_days = 59L)), 61L)
# month-end row 60 is not > 60, so the first rebalance is row 91
expect_identical(first_valid(portf_return_momo(x, 3, n_days = 60L)), 92L)


### series ending mid-month ###########################################
#
# The last row is always a rebalance row, so 'last_weights' holds the
# weights for the next period even when the data ends mid-month. Rows
# 35:75 rank B first; rows 20:60 rank A first.

x75 <- x[1:75]
r <- portf_return_momo(x75, n_assets = 1, n_days = n_days)
expect_equal(as.vector(coredata(attr(r, "last_weights"))), c(0, 1, 0, 0))
expect_equal(unname(coredata(attr(r, "weights"))[75L, ]), c(1, 0, 0, 0))
expect_identical(nrow(r), 75L)


### invalid momo_type #################################################

expect_error(portf_return_momo(x, momo_type = "bogus"))
expect_error(portf_return_momo_equal_risk(x, momo_type = "bogus"))
expect_error(portf_return_momo_min_var(x, momo_type = "bogus"))
expect_error(portf_return_momo_efficient(x, momo_type = "bogus"))

# validated before the loop, so it errors even when no month-end row is
# greater than 'n_days'
expect_error(portf_return_momo(x, n_days = n_obs, momo_type = "bogus"))
expect_error(portf_return_momo_equal_risk(x, n_days = n_obs,
                                          momo_type = "bogus"))
expect_error(portf_return_momo_min_var(x, n_days = n_obs,
                                       momo_type = "bogus"))
expect_error(portf_return_momo_efficient(x, n_days = n_obs,
                                         momo_type = "bogus"))

# the choices are visible in each signature
momo_types <- c("relative", "positive", "above average", "sharpe")
for (f in list(portf_return_momo, portf_return_momo_equal_risk,
               portf_return_momo_min_var, portf_return_momo_efficient)) {
    expect_identical(eval(formals(f)$momo_type), momo_types)
}


### invalid scale_exposure ############################################

expect_error(portf_return_momo(x, scale_exposure = NA), "TRUE or FALSE")
expect_error(portf_return_momo(x, scale_exposure = "yes"), "TRUE or FALSE")
expect_error(portf_return_momo(x, scale_exposure = c(TRUE, FALSE)),
             "TRUE or FALSE")
expect_error(portf_return_momo_equal_risk(x, scale_exposure = 1),
             "TRUE or FALSE")
expect_error(portf_return_momo_min_var(x, scale_exposure = NULL),
             "TRUE or FALSE")
expect_error(portf_return_momo_efficient(x, scale_exposure = NA),
             "TRUE or FALSE")


### cash ##############################################################
#
# 'xc' is 'x' plus a constant-return Cash column. Cash is excluded from
# the assets, so weights match the runs on 'x', and uninvested weight
# earns the cash return.

cash_r <- 0.0001
xc <- cbind(x, xts(rep(cash_r, n_obs), idx))
colnames(xc) <- c(colnames(x), "Cash")

# portf_return_momo with and without 'cash'; with "positive" and n_assets
# = 3, 1 asset qualifies at the last 2 month-ends, so the unscaled
# version is uninvested and the scaled version is 1/3 invested
for (scale in c(FALSE, TRUE)) {
    info <- paste("cash, scale_exposure =", scale)
    r <- portf_return_momo(x, n_assets = 3, n_days = n_days,
                           momo_type = "positive", scale_exposure = scale)
    rc <- portf_return_momo(xc, n_assets = 3, n_days = n_days,
                            momo_type = "positive", scale_exposure = scale,
                            cash = "Cash")

    w <- coredata(attr(r, "weights"))
    expect_equal(coredata(attr(rc, "weights")), w, info = info)
    expect_equal(coredata(attr(rc, "last_weights")),
                 coredata(attr(r, "last_weights")), info = info)
    expect_equal(as.vector(coredata(rc)),
                 as.vector(coredata(r)) + (1 - rowSums(w)) * cash_r,
                 info = info)

    # rows before the first rebalance are still NA
    expect_true(all(is.na(rc[seq_len(month_ends[1L])])), info = info)
}

# uninvested months earn exactly the cash return
rc <- portf_return_momo(xc, n_assets = 3, n_days = n_days,
                        momo_type = "positive", cash = "Cash")
expect_equal(as.vector(rc[(month_ends[3L] + 1L):n_obs]),
             rep(cash_r, n_obs - month_ends[3L]))

# each function accepts 'cash' and excludes the column from its assets
for (spec in optim_specs) {
    if (!requireNamespace(spec$pkg, quietly = TRUE)) next
    r <- spec$fun(x, n_assets = 3, n_days = n_days, n_days_vol = n_days_vol,
                  momo_type = "positive")
    rc <- spec$fun(xc, n_assets = 3, n_days = n_days,
                   n_days_vol = n_days_vol, momo_type = "positive",
                   cash = "Cash")
    w <- coredata(attr(r, "weights"))
    expect_equal(coredata(attr(rc, "weights")), w, info = spec$name)
    expect_equal(as.vector(coredata(rc)),
                 as.vector(coredata(r)) + (1 - rowSums(w)) * cash_r,
                 info = spec$name)
}

# portf_return_equal_risk is fully invested, so 'cash' only removes the
# column from its assets
if (requireNamespace("FRAPO", quietly = TRUE)) {
    expect_equal(portf_return_equal_risk(xc, n_days = n_days,
                                         n_days_vol = n_days_vol,
                                         cash = "Cash"),
                 portf_return_equal_risk(x, n_days = n_days,
                                         n_days_vol = n_days_vol))
}

# a cash-like column left in the assets warns; passing it as 'cash'
# doesn't
expect_warning(portf_return_momo(xc, n_assets = 3, n_days = n_days),
               "Cash")
expect_silent(portf_return_momo(xc, n_assets = 3, n_days = n_days,
                                cash = "Cash"))
expect_silent(portf_return_momo(x, n_assets = 3, n_days = n_days))

# invalid 'cash'
expect_error(portf_return_momo(xc, cash = "Nope"), "'cash' must be")
expect_error(portf_return_momo(xc, cash = c("Cash", "A")), "'cash' must be")
expect_error(portf_return_momo(xc, cash = 5L), "'cash' must be")
expect_error(portf_return_momo(xc, cash = NA_character_), "'cash' must be")


### exec_delay ########################################################
#
# exec_delay = 1 holds each month-end's weights starting one row later,
# and leaves 'last_weights' unchanged.

for (scale in c(FALSE, TRUE)) {
    info <- paste("exec_delay, scale_exposure =", scale)
    r0 <- portf_return_momo(xc, n_assets = 3, n_days = n_days,
                            momo_type = "positive", scale_exposure = scale,
                            cash = "Cash")
    r1 <- portf_return_momo(xc, n_assets = 3, n_days = n_days,
                            momo_type = "positive", scale_exposure = scale,
                            cash = "Cash", exec_delay = 1L)

    w0 <- coredata(attr(r0, "weights"))
    w1 <- coredata(attr(r1, "weights"))
    expect_equal(w1[-1L, ], w0[-n_obs, ], info = info)
    expect_true(all(is.na(w1[seq_len(month_ends[1L] + 1L), ])), info = info)
    expect_equal(coredata(attr(r1, "last_weights")),
                 coredata(attr(r0, "last_weights")), info = info)
    expect_equal(as.vector(coredata(r1)),
                 rowSums(coredata(x) * w1) + (1 - rowSums(w1)) * cash_r,
                 info = info)
}

# default is 0, and every function accepts it
expect_identical(portf_return_momo(x, n_assets = 3, n_days = n_days),
                 portf_return_momo(x, n_assets = 3, n_days = n_days,
                                   exec_delay = 0L))
for (spec in optim_specs) {
    if (!requireNamespace(spec$pkg, quietly = TRUE)) next
    r0 <- spec$fun(x, n_assets = 3, n_days = n_days, n_days_vol = n_days_vol)
    r1 <- spec$fun(x, n_assets = 3, n_days = n_days, n_days_vol = n_days_vol,
                   exec_delay = 1L)
    expect_equal(coredata(attr(r1, "weights"))[-1L, ],
                 coredata(attr(r0, "weights"))[-n_obs, ], info = spec$name)
}
if (requireNamespace("FRAPO", quietly = TRUE)) {
    r0 <- portf_return_equal_risk(x, n_days = n_days, n_days_vol = n_days_vol)
    r1 <- portf_return_equal_risk(x, n_days = n_days, n_days_vol = n_days_vol,
                                  exec_delay = 1L)
    expect_equal(coredata(attr(r1, "weights"))[-1L, ],
                 coredata(attr(r0, "weights"))[-n_obs, ])
}

# invalid exec_delay
for (bad in list(-1L, 1.5, NA_integer_, c(0L, 1L), "1", NULL)) {
    expect_error(portf_return_momo(x, exec_delay = bad),
                 "non-negative whole number", info = deparse(bad))
}
expect_error(portf_return_equal_risk(x, exec_delay = -1L),
             "non-negative whole number")
