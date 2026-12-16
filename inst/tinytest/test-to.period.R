# ensure first group is included in output
info_msg <- "test.to.frequency_includes_first_group"
data(sample_matrix)
x <- as.xts(sample_matrix)
x$Volume <- 1
tf <- xts:::to.frequency(x, x$Volume, 90, name=NULL)
tp <- .Call(xts:::C_toPeriod, x, c(0L, 90L, 180L), TRUE, 5L, FALSE, FALSE,
            c("Open", "High", "Low", "Close", "Volume"))
expect_identical(tf, tp, info = info_msg)

info_msg <- "test.to.period_custom_endpoints"
data(sample_matrix)
x <- as.xts(sample_matrix)
ep <- endpoints(x, "months", 1)
y1 <- to.period(x, "months", 1)
y2 <- to.period(x, ep)
expect_identical(y1, y2, info = info_msg)

# period must be character or numeric
expect_error(to.period(x, TRUE), info = "period must be character or numeric")

# 'k' and 'indexAt' are ignored
expect_warning(to.period(x, ep, k = 2),
               info = "'k' is ignored when endpoints are provided")
expect_warning(to.period(x, ep, indexAt = ""),
               info = "'indexAt' is ignored when endpoints are provided")

# na.rm argument validation
info_msg <- "test.to.period_na.rm_validation"
expect_error(to.period(x, "months", na.rm = NA),
             pattern = "'na.rm' must be NULL, TRUE, or FALSE", fixed = TRUE,
             info = info_msg)
expect_error(to.period(x, "months", na.rm = logical()),
             pattern = "'na.rm' must be NULL, TRUE, or FALSE", fixed = TRUE,
             info = info_msg)
expect_error(to.period(x, "months", na.rm = c(TRUE, FALSE)),
             pattern = "'na.rm' must be NULL, TRUE, or FALSE", fixed = TRUE,
             info = info_msg)
expect_error(to.period(x, "months", na.rm = 1),
             pattern = "'na.rm' must be NULL, TRUE, or FALSE", fixed = TRUE,
             info = info_msg)
expect_error(to.period(x, "months", na.rm = "TRUE"),
             pattern = "'na.rm' must be NULL, TRUE, or FALSE", fixed = TRUE,
             info = info_msg)

# na.rm warning vs silence when NAs are present or absent
info_msg <- "test.to.period_na.rm_warnings"
x_na <- x
x_na[2, 1] <- NA_real_
expect_warning(y_default <- to.period(x_na, "months", name = "x"),
               pattern = "missing values removed from data", fixed = TRUE,
               info = info_msg)
expect_warning(y_null <- to.period(x_na, "months", name = "x", na.rm = NULL),
               pattern = "missing values removed from data", fixed = TRUE,
               info = info_msg)
expect_silent(y_true <- to.period(x_na, "months", name = "x", na.rm = TRUE),
              info = info_msg)
expect_silent(y_false <- to.period(x_na, "months", name = "x", na.rm = FALSE),
              info = info_msg)
expect_identical(y_default, y_null, info = info_msg)
expect_identical(y_default, y_true, info = info_msg)

# no warning when data contain no NAs
expect_silent(y_clean_null <- to.period(x, "months", name = "x", na.rm = NULL),
              info = info_msg)
expect_silent(y_clean_true <- to.period(x, "months", name = "x", na.rm = TRUE),
              info = info_msg)
expect_silent(y_clean_false <- to.period(x, "months", name = "x", na.rm = FALSE),
              info = info_msg)
expect_identical(y_clean_null, y_clean_true, info = info_msg)
expect_identical(y_clean_null, y_clean_false, info = info_msg)

# univariate double with NA in start, middle, end, all-NA, and non-NA periods
info_msg <- "test.to.period_na.rm_FALSE_univariate_double"
dates_u <- as.Date(c(
  "2020-01-01", "2020-01-02", "2020-01-03",
  "2020-02-01", "2020-02-02", "2020-02-03",
  "2020-03-01", "2020-03-02", "2020-03-03",
  "2020-04-01", "2020-04-02", "2020-04-03",
  "2020-05-01", "2020-05-02", "2020-05-03"
))
xu <- xts(c(
  NA_real_, 10, 20,
  10, NA_real_, 20,
  10, 20, NA_real_,
  NA_real_, NA_real_, NA_real_,
  12, 18, 15
), dates_u)
res_u <- to.period(xu, "months", name = NULL, na.rm = FALSE)
exp_u <- xts(
  matrix(
    c(
      NA_real_, NA_real_, NA_real_, 20,
      10,       NA_real_, NA_real_, 20,
      10,       NA_real_, NA_real_, NA_real_,
      NA_real_, NA_real_, NA_real_, NA_real_,
      12,       18,       12,       15
    ),
    ncol = 4, byrow = TRUE,
    dimnames = list(NULL, c("Open", "High", "Low", "Close"))
  ),
  as.Date(c("2020-01-03", "2020-02-03", "2020-03-03", "2020-04-03", "2020-05-03"))
)
expect_identical(res_u, exp_u, info = info_msg)

# indexAt = "startof" preserves timestamp of leading NA observation
info_msg <- "test.to.period_na.rm_FALSE_startof"
res_u_start <- to.period(xu, "months", indexAt = "startof", name = NULL, na.rm = FALSE)
exp_u_start <- xts(
  coredata(exp_u),
  as.Date(c("2020-01-01", "2020-02-01", "2020-03-01", "2020-04-01", "2020-05-01"))
)
expect_identical(res_u_start, exp_u_start, info = info_msg)

# NaN, NA + NaN, and Inf/-Inf handling for double
info_msg <- "test.to.period_na.rm_FALSE_nan_inf"
dates_s <- as.Date(c(
  "2020-01-01", "2020-01-02", "2020-01-03",
  "2020-02-01", "2020-02-02", "2020-02-03",
  "2020-03-01", "2020-03-02", "2020-03-03",
  "2020-04-01", "2020-04-02", "2020-04-03"
))
xs <- xts(c(
  10, NaN, 20,
  NaN, NA_real_, 20,
  NA_real_, NaN, 20,
  -Inf, 10, Inf
), dates_s)
res_s <- to.period(xs, "months", name = NULL, na.rm = FALSE)
expect_identical(as.numeric(res_s[1, c("Open", "Close")]), c(10, 20), info = info_msg)
expect_true(is.nan(res_s[1, "High"]) && is.nan(res_s[1, "Low"]), info = info_msg)
# NA dominates NaN in High/Low (matching base R max()/min())
expect_true(is.nan(res_s[2, "Open"]), info = info_msg)
expect_true(is.na(res_s[2, "High"]) && !is.nan(res_s[2, "High"]), info = info_msg)
expect_true(is.na(res_s[2, "Low"])  && !is.nan(res_s[2, "Low"]),  info = info_msg)
expect_identical(as.numeric(res_s[2, "Close"]), 20, info = info_msg)
expect_true(is.na(res_s[3, "Open"]) && !is.nan(res_s[3, "Open"]), info = info_msg)
expect_true(is.na(res_s[3, "High"]) && !is.nan(res_s[3, "High"]), info = info_msg)
expect_true(is.na(res_s[3, "Low"])  && !is.nan(res_s[3, "Low"]),  info = info_msg)
expect_identical(as.numeric(res_s[4, ]), c(-Inf, Inf, -Inf, Inf), info = info_msg)

# univariate integer with NA_integer_
info_msg <- "test.to.period_na.rm_FALSE_univariate_integer"
xi <- xts(c(
  NA_integer_, 10L, 20L,
  10L, NA_integer_, 20L,
  10L, 20L, NA_integer_,
  NA_integer_, NA_integer_, NA_integer_,
  12L, 18L, 15L
), dates_u)
res_i <- to.period(xi, "months", name = NULL, na.rm = FALSE)
exp_i <- xts(
  matrix(
    c(
      NA_integer_, NA_integer_, NA_integer_, 20L,
      10L,         NA_integer_, NA_integer_, 20L,
      10L,         NA_integer_, NA_integer_, NA_integer_,
      NA_integer_, NA_integer_, NA_integer_, NA_integer_,
      12L,         18L,         12L,         15L
    ),
    ncol = 4, byrow = TRUE,
    dimnames = list(NULL, c("Open", "High", "Low", "Close"))
  ),
  as.Date(c("2020-01-03", "2020-02-03", "2020-03-03", "2020-04-03", "2020-05-03"))
)
expect_identical(res_i, exp_i, info = info_msg)

# OHLCVA (double) per-column NA propagation
info_msg <- "test.to.period_na.rm_FALSE_ohlcva_double"
ohlcva_d <- xts(
  matrix(
    c(
      # Month 1: only middle Volume is NA
      10, 12,  9, 11, 100,       11,
      11, 15, 10, 14, NA_real_,  14,
      14, 16, 13, 15, 200,       15,
      # Month 2: middle Open/Close/Adjusted are NA (not period endpoints)
      20, 22, 19, 21, 50,        21,
      NA, 25, 18, NA, 60,        NA,
      24, 26, 20, 25, 70,        25,
      # Month 3: High NA on day 1, Adjusted NA on day 3
      30, NA, 28, 31, 10,        31,
      31, 35, 29, 32, 20,        32,
      32, 34, 27, 33, 30,        NA,
      # Month 4: NaN in Volume
      40, 42, 39, 41, 10,        41,
      41, 45, 40, 44, NaN,       44,
      44, 46, 43, 45, 20,        45
    ),
    ncol = 6, byrow = TRUE,
    dimnames = list(NULL, c("Open", "High", "Low", "Close", "Volume", "Adjusted"))
  ),
  dates_s
)
res_ohlcva <- to.period(ohlcva_d, "months", name = NULL, na.rm = FALSE)
exp_ohlcva <- xts(
  matrix(
    c(
      10, 16,       9,  15, NA_real_, 15,
      20, 26,       18, 25, 180,      25,
      30, NA_real_, 27, 33, 60,       NA_real_,
      40, 46,       39, 45, NaN,      45
    ),
    ncol = 6, byrow = TRUE,
    dimnames = list(NULL, c("Open", "High", "Low", "Close", "Volume", "Adjusted"))
  ),
  as.Date(c("2020-01-03", "2020-02-03", "2020-03-03", "2020-04-03"))
)
expect_identical(res_ohlcva, exp_ohlcva, info = info_msg)
expect_true(is.na(res_ohlcva[1, "Volume"]) && !is.nan(res_ohlcva[1, "Volume"]), info = info_msg)
expect_true(is.nan(res_ohlcva[4, "Volume"]), info = info_msg)

# OHLCV (integer) NA propagation and integer Volume overflow
info_msg <- "test.to.period_na.rm_FALSE_ohlcv_integer"
dates_6 <- as.Date(c(
  "2020-01-01", "2020-01-02", "2020-01-03",
  "2020-02-01", "2020-02-02", "2020-02-03"
))
ohlcv_i <- xts(
  matrix(
    c(
      10L, 12L,         9L,          11L, 100L,
      11L, 15L,         10L,         14L, NA_integer_,
      14L, 16L,         13L,         15L, 200L,
      20L, 22L,         19L,         21L, 50L,
      21L, NA_integer_, 18L,         24L, 60L,
      24L, 26L,         NA_integer_, 25L, 70L
    ),
    ncol = 5, byrow = TRUE,
    dimnames = list(NULL, c("Open", "High", "Low", "Close", "Volume"))
  ),
  dates_6
)
res_ohlcv_i <- to.period(ohlcv_i, "months", name = NULL, na.rm = FALSE)
exp_ohlcv_i <- xts(
  matrix(
    c(
      10L, 16L,         9L,          15L, NA_integer_,
      20L, NA_integer_, NA_integer_, 25L, 180L
    ),
    ncol = 5, byrow = TRUE,
    dimnames = list(NULL, c("Open", "High", "Low", "Close", "Volume"))
  ),
  as.Date(c("2020-01-03", "2020-02-03"))
)
expect_identical(res_ohlcv_i, exp_ohlcv_i, info = info_msg)

# integer Volume overflow (positive, negative, and NA taking precedence over overflow)
info_msg <- "test.to.period_integer_volume_overflow"
ohlcv_ovf <- ohlcv_i[1:3, ]
ohlcv_ovf[, "Volume"] <- c(2000000000L, 2000000000L, 1L)
expect_warning(
  res_ovf <- to.period(ohlcv_ovf, "months", name = NULL, na.rm = FALSE),
  pattern = "integer overflow in Volume", fixed = TRUE,
  info = info_msg
)
expect_identical(as.integer(res_ovf[, "Volume"]), NA_integer_, info = info_msg)

ohlcv_neg_ovf <- ohlcv_i[1:3, ]
ohlcv_neg_ovf[, "Volume"] <- c(-2147483647L, -1L, 0L)
expect_warning(
  res_neg_ovf <- to.period(ohlcv_neg_ovf, "months", name = NULL, na.rm = FALSE),
  pattern = "integer overflow in Volume", fixed = TRUE,
  info = info_msg
)
expect_identical(as.integer(res_neg_ovf[, "Volume"]), NA_integer_, info = info_msg)

ohlcv_ovf_na <- ohlcv_i[1:3, ]
ohlcv_ovf_na[, "Volume"] <- c(2000000000L, 2000000000L, NA_integer_)
expect_silent(
  res_ovf_na <- to.period(ohlcv_ovf_na, "months", name = NULL, na.rm = FALSE),
  info = info_msg
)
expect_identical(as.integer(res_ovf_na[, "Volume"]), NA_integer_, info = info_msg)

# OHLC = FALSE with na.rm = FALSE vs na.rm = TRUE
info_msg <- "test.to.period_na.rm_OHLC_FALSE"
res_noohlc_false <- to.period(xu, "months", OHLC = FALSE, na.rm = FALSE)
expect_identical(
  res_noohlc_false,
  xu[c(3L, 6L, 9L, 12L, 15L), ],
  info = info_msg
)
res_noohlc_true <- to.period(xu, "months", OHLC = FALSE, na.rm = TRUE)
expect_identical(
  res_noohlc_true,
  na.omit(xu)[c(2L, 4L, 6L, 9L), ],
  info = info_msg
)

# all-NA input: errors cleanly (no segfault) when na.rm = NULL/TRUE, succeeds when na.rm = FALSE
info_msg <- "test.to.period_all_na"
x_all_na <- xts(c(NA_real_, NA_real_), as.Date(c("2020-01-01", "2020-01-02")))
expect_warning(
  expect_error(to.period(x_all_na, "months"),
               pattern = "contains no data", fixed = TRUE,
               info = info_msg),
  pattern = "missing values removed from data", fixed = TRUE,
  info = info_msg
)
expect_error(
  withCallingHandlers(
    to.period(x_all_na, "months", na.rm = TRUE),
    warning = function(w) stop("unexpected warning: ", conditionMessage(w))
  ),
  pattern = "contains no data", fixed = TRUE,
  info = info_msg
)
res_all_na <- to.period(x_all_na, "months", name = NULL, na.rm = FALSE)
expect_identical(
  res_all_na,
  xts(matrix(NA_real_, nrow = 1, ncol = 4,
             dimnames = list(NULL, c("Open", "High", "Low", "Close"))),
      as.Date("2020-01-02")),
  info = info_msg
)

# custom endpoints + wrappers (to.monthly) + non-xts (matrix) with na.rm
info_msg <- "test.to.period_na.rm_wrappers_and_custom_ep"
expect_identical(
  to.period(xu, c(0L, 3L, 6L, 9L, 12L, 15L), name = NULL, na.rm = FALSE),
  exp_u,
  info = info_msg
)
expect_silent(res_mo_false <- to.monthly(xu, name = NULL, na.rm = FALSE), info = info_msg)
expect_identical(coredata(res_mo_false), coredata(exp_u), info = info_msg)
expect_silent(res_mo_true <- to.monthly(xu, name = NULL, na.rm = TRUE), info = info_msg)
expect_warning(res_mo_null <- to.monthly(xu, name = NULL),
               pattern = "missing values removed from data", fixed = TRUE,
               info = info_msg)
expect_identical(res_mo_true, res_mo_null, info = info_msg)

m_na <- sample_matrix
m_na[2, "High"] <- NA_real_
expect_silent(res_mat <- to.monthly(m_na, na.rm = FALSE), info = info_msg)
expect_true(is.matrix(res_mat), info = info_msg)
expect_true(is.na(res_mat[1, "m_na.High"]), info = info_msg)
expect_false(is.na(res_mat[1, "m_na.Open"]), info = info_msg)
