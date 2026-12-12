data("aaa_returns", package = "ftblog")
data("aaa_returns_revised", package = "ftblog")
x <- aaa_returns_revised

# same shape, columns and symbols as aaa_returns
expect_identical(colnames(x), colnames(aaa_returns))
expect_identical(attr(x, "symbols"), attr(aaa_returns, "symbols"))
expect_identical(index(x), index(aaa_returns))
expect_false(anyNA(x))

# only the replaced spans differ
changed <- function(col) index(x)[coredata(x[, col] != aaa_returns[, col])]
gold <- changed("Gold")
expect_true(min(gold) >= as.Date("2000-08-31"))
expect_true(max(gold) < as.Date("2004-11-19"))
other <- setdiff(colnames(x), "Gold")
expect_identical(coredata(x[, other]), coredata(aaa_returns[, other]))
