# Do I take weekends off? Fisher's exact test
# Lesson 4 of the guide. In the report: analysis 2, Fisher's exact test
# Open R Assignment.Rproj first. Run one line at a time with Ctrl+Enter.

# ---- Set-up: the data and the worked-out columns (as in d01-the-data.R) ----
d <- read.table("portfolio/days.txt", header = TRUE)   # read the file: one row per day
d$date    <- as.Date(d$date)                                 # read the dates as dates
d$weekend <- weekdays(d$date) %in% c("Saturday", "Sunday")   # TRUE at weekends
d$wispr   <- d$date >= as.Date("2026-10-19")                 # TRUE from 19 October
u <- d[d$messages > 0, ]                  # keep only the days I used Claude
u$wpm <- round(u$words / u$messages)      # words per message, to a whole number
u$apm <- round(u$actions / u$messages)    # actions per message, to a whole number

# ---- Chunk "fisher-table": the table first ----

# Count the days in each combination: rows weekend FALSE/TRUE, columns used FALSE/TRUE.
M <- table(weekend = d$weekend, used = d$messages > 0)   # count the days in each box

# Show it. Expect: weekdays 4 without Claude, 42 with; weekend days 2 without, 16 with.
M

# Extra, not in the portfolio: the marginal totals (46 and 18 days; 6 and 58 days).
addmargins(M)

# ---- Chunk "fisher": the test ----
# H0: Prob(used | weekend) = Prob(used | weekday).  H1: they differ.  Two-sided.

# Fisher's exact test. Expect p-value = 1.
fisher.test(M)                    # Fisher's exact test, two-sided unless told otherwise

# ---- Chunk "fisher-check": why the p-value is 1 ----

# dhyper(x, m, n, k) draws k days like balls from an urn of m white (weekend days) and
# n black (weekdays), and gives the chance of x white ones. Here k = 6, my 6 days off.
# round(..., 3) keeps 3 decimals. Expect 0.125 0.329 0.333 0.165 0.042 0.005 0.000:
# the third number, 2 weekend days off (mine), is the largest, so every outcome is
# no more probable than mine, every one counts as "more extreme", and they add up to 1.
# Draw my 6 days off at random from 18 weekend days and 46 weekdays, as the null says:
round(dhyper(0:6, 18, 46, 6), 3)   # the chance that 0, 1, ..., 6 of them are weekend days

# ---- Chunk "fisher-whatif": two more weekend days off ----

# matrix(numbers, 2, 2) builds a table of 2 rows and 2 columns, filling it column by
# column: the first column (not used) gets 4 weekdays and 4 weekend days, the second
# (used) 42 weekdays and 14 weekend days. The lecturer built his 30 November Fisher table
# the same way: matrix(c(9, 6, 32, 24), 2, 2).
M2 <- matrix(c(4, 4, 42, 14), 2, 2)   # rows: weekdays, weekends; columns: not used, used

# Show the table. It has no names, so R labels the rows [1,] and [2,] and the columns
# [,1] and [,2]. Expect 4 and 42 in the first row, 4 and 14 in the second.
M2

# Run the test again on this table. Expect p-value = 0.2058: still above 5%, so still no
# conclusion. The odds ratio, 0.34, and its interval are not used in the portfolio.
fisher.test(M2)                       # the same test on this table
