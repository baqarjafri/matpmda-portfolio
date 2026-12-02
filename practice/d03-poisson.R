# Do my messages come at a steady rate, or in bursts? Poisson fit and chi-square
# Lesson 3 of the guide. In the report: analysis 1, Poisson fit and chi-square test (Figures 4 and 5)
# Open R Assignment.Rproj first. Run one line at a time with Ctrl+Enter.

# ---- Set-up: the data and the worked-out columns (as in d01-the-data.R) ----
d <- read.table("portfolio/days.txt", header = TRUE)   # read the file: one row per day
d$date    <- as.Date(d$date)                                 # read the dates as dates
d$weekend <- weekdays(d$date) %in% c("Saturday", "Sunday")   # TRUE at weekends
d$wispr   <- d$date >= as.Date("2026-10-19")                 # TRUE from 19 October
u <- d[d$messages > 0, ]                  # keep only the days I used Claude
u$wpm <- round(u$words / u$messages)      # words per message, to a whole number
u$apm <- round(u$actions / u$messages)    # actions per message, to a whole number

# The colours, each with one meaning in every figure (as in d02-first-look.R).
blue      <- "#2a78d6"   # weekdays, and the days in general
orange    <- "#eb6834"   # weekend days
grey      <- "#8a8984"   # before Wispr Flow, and what I compare with
green     <- "#008300"   # with Wispr Flow
red       <- "#e34948"   # my result, marked on a test's picture
lightblue <- "#9ec5f4"   # the bars of a histogram

# Extra, not in the portfolio: the PDF's slim margins.
par(mar = c(4.2, 4.2, 1, 1))

# ---- Chunk "poisson": the fit and the test ----
# H0: messages per day follow a Poisson distribution with lambda = the mean.
# H1: they do not.
# Side: the upper tail, because B only grows as the fit gets worse.

# Lambda estimated by the mean: 1705 messages / 64 days. Expect 26.64.
lambda <- mean(d$messages)                     # lambda: my average messages per day

# The days I observed in each of the five groups.
# %in% 23:25 asks whether a day's count is 23, 24 or 25; sum counts the TRUEs.
observed <- c(sum(d$messages <= 22),           # days with 0 to 22 messages
              sum(d$messages %in% 23:25),      # 23 to 25
              sum(d$messages %in% 26:28),      # 26 to 28
              sum(d$messages %in% 29:31),      # 29 to 31
              sum(d$messages >= 32))           # 32 or more

# The chance of each group under a Poisson distribution; the last group takes everything
# above 31.
prob <- c(sum(dpois(0:22, lambda)),            # the chance of each group, if Poisson
          sum(dpois(23:25, lambda)),
          sum(dpois(26:28, lambda)),
          sum(dpois(29:31, lambda)),
          1 - sum(dpois(0:31, lambda)))

# Times 64 days: the expected days in each group, all well above 5.
expected <- 64 * prob                          # expected days in each group

# Show the observed days, group 1 to group 5. Expect 30 4 4 4 22.
observed                                       # days I observed in each group

# Show the expected days to one decimal place. Expect 13.7 13.5 14.5 11.3 11.0.
round(expected, 1)                             # days a Poisson expects in each group

# Pearson's statistic, the badness of fit: each gap squared, divided by the expected
# count, then all five added.
B <- sum((observed - expected)^2 / expected)   # Pearson's chi-square statistic

# Show it. Expect 49.25.
B

# The area under the chi-square curve beyond B, with 3 degrees of freedom.
# Expect 1.15e-10.
# degrees of freedom: 5 groups, less 1 for the total, less 1 for lambda
pchisq(B, df = 5 - 1 - 1, lower.tail = FALSE)

# The mean of messages per day. Expect 26.64.
mean(d$messages)                               # for a Poisson, the mean ...

# Their variance. Expect 357.3: 13 times the mean, where a Poisson would have them equal.
var(d$messages)                                # ... and the variance are equal

# ---- Chunk "poisson-plot": Figure 4 ----

# 1:5 is the group numbers along the bottom, observed the days up the side. As in
# Figure 2, type = "h" draws a vertical line from zero up to each value; lwd = 6 makes
# them thick, like bars, in blue. ylim = c(0, 32) runs the y axis from 0 to 32, so the
# tallest bar (30 days) fits.
plot(1:5, observed, type = "h", lwd = 6, col = blue, ylim = c(0, 32),
     xlab = "Group of days", ylab = "Number of days")   # observed: one bar per group

# points() adds to the plot already drawn: one solid grey dot (pch = 16) per group at the
# days expected under a Poisson, 1.8 times the usual size (cex = 1.8).
points(1:5, expected, pch = 16, cex = 1.8, col = grey)  # expected if Poisson

# ---- Chunk "poisson-curve": Figure 5, where my B lies ----

# seq() makes the values of B to draw: from 0 to 55 in steps of 0.1 (551 values).
x <- seq(from = 0, to = 55, by = 0.1)                    # values of B to draw

# The chi-square curve with 3 degrees of freedom: the values B takes if the null is true.
# dchisq() gives the curve's height at each x, and type = "l" joins the points with a
# line instead of drawing dots. The lecturer's chi-square specimen draws it the same way:
# plot(x, dchisq(x, df = 3), type = "l").
plot(x, dchisq(x, df = 3), type = "l", lwd = 2,           # B if the null is true
     xlab = "B, the badness of fit", ylab = "Density")

# A dashed line at the 5% cut-off: qchisq(0.95, df = 3) is the value with 95% of the curve
# to its left, so a B beyond it happens only one time in 20 if the null is true.
abline(v = qchisq(0.95, df = 3), lty = 2)                 # the 5% cut-off: 7.8

# A red line at my B, 49.25: far beyond the cut-off.
abline(v = B, col = red, lwd = 2)                         # my B: 49.3

# Extra, not in the portfolio: the 5% cut-off as a number. Expect 7.81.
qchisq(0.95, df = 3)

# ---- Extra, not in the portfolio: each group's share of B ----
round((observed - expected)^2 / expected, 2)
