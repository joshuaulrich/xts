info_msg <- "test rollapply.xts() handles multi-element 'width'"
x <- .xts(1:6, 1:6)
rsum <- rollapply(x, width = 1:6, FUN = sum)
csum <- cumsum(x)
expect_equal(rsum, csum, info = info_msg)
# ensure rollapply.xts() gives same result as rollapply.zoo()
zsum <- as.xts(rollapplyr(as.zoo(x), width = 1:6, FUN = sum))
expect_equivalent(rsum, zsum, info = info_msg)

info_msg <- "a single rolling window preserves one result per column (#367)"
dates <- as.Date("2026-01-01") + 0:2
x <- xts(cbind(A = c(1, NA, 3), B = c(2, 3, 4)), dates)
expected <- xts(cbind(A = NA_real_, B = 3), dates[2])
expect_equal(rollmean(x, 3, fill = NULL), expected, info = info_msg)

expected <- xts(cbind(A = NA_real_, B = 2.5), dates[2])
expect_equal(rollapply(x, 2, mean, by = 4, fill = NULL), expected, info = info_msg)
