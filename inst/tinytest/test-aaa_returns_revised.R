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
expect_identical(min(gold), as.Date("1996-02-01"))
expect_true(max(gold) < as.Date("2004-11-19"))
intl_re <- changed("International.Real.Estate")
expect_true(min(intl_re) >= as.Date("2004-09-10"))
expect_true(max(intl_re) < as.Date("2006-12-20"))
for (col in c("Intermediate.Term.Treasury", "Long.Term.Treasury")) {
    expect_true(max(changed(col)) < as.Date("2002-07-31"))
}
other <- setdiff(colnames(x), c("Gold", "International.Real.Estate",
                                "Intermediate.Term.Treasury",
                                "Long.Term.Treasury"))
expect_identical(coredata(x[, other]), coredata(aaa_returns[, other]))
