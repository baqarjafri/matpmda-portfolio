# Did Wispr Flow change how much I write? Welch's two-sample t test
# In the report: analysis 5, Welch's two-sample t test (Figures 8 and 9)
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

# ==== Analysis 5: did Wispr Flow change how much I write? ====

# ---- Chunk "welch-plot": Figure 8, the picture first ----

# The words per message of the days before Wispr Flow, up to 18 October. ! means "not",
# so !u$wispr is TRUE on the days before 19 October, and the square brackets keep those
# days' wpm (the lecturer's a$used[!free] in his portfolio video).
before <- u$wpm[!u$wispr]                          # the 24 days before 19 October

# The words per message of the days with Wispr Flow, from 19 October: where u$wispr is TRUE
# (the lecturer's a$used[free]).
after  <- u$wpm[u$wispr]                           # the 34 days from 19 October

# One box for each period, before on the left and after on the right; names labels them.
# Box: middle half of the days; thick line: median; whiskers: the furthest days within
# 1.5 box-lengths; an open circle: a day beyond them (197 words per message before
# Wispr Flow, 200 with it). col fills the boxes with R's named colours "grey85", a light
# grey, and "lightgreen": pale versions of the grey and green of Figure 3.
boxplot(before, after, names = c("before Wispr Flow", "with Wispr Flow"),
        col = c("grey85", "lightgreen"),           # one box for each period
        xlab = "Period", ylab = "Words per message that day")

# Minimum, quartiles, median, mean and maximum of the left box.
# Expect a median of 85.5 and a mean of 96.42.
summary(before)                                    # the numbers behind the left box

# The same for the right box. Expect a median of 94.5 and a mean of 91.00.
summary(after)                                     # the numbers behind the right box

# Extra, not in the portfolio: how many days in each period. Expect 24 and 34.
length(before)
length(after)

# ---- Chunk "welch": the test ----
# H0: mean words per message is the same before and with Wispr Flow.  H1: the means differ.
# Two-sided, because the change could go either way.

# Welch's two-sample t test; the difference is after minus before.
# Expect t = -0.525, df = 47.5, p-value = 0.6018.
t.test(after, before)                    # Welch's test, two-sided

# ---- Extra, not in the portfolio: t by hand ----
# The gap between the means divided by its standard error. Expect -5.4 / 10.3 = -0.525.

# The gap between the means: expect -5.42.
gap <- mean(after) - mean(before)
gap

# Its standard error, Welch's way: each group's variance over its size, added, then the
# square root.
# Expect 10.31.
se <- sqrt(var(after) / length(after) + var(before) / length(before))
se

# t: expect -0.525, as t.test() gave.
gap / se

# ---- Chunk "welch-curve": Figure 9, where my t lies ----

# seq() makes the values of t to draw: from -4 to 4 in steps of 0.01 (801 values).
x <- seq(from = -4, to = 4, by = 0.01)                 # values of t to draw

# The t curve with 47.5 degrees of freedom, the df that t.test() printed above: the values
# t takes if the null is true. dt() gives the curve's height at each x, and type = "l"
# joins the points with a line.
plot(x, dt(x, df = 47.5), type = "l", lwd = 2,          # df from the output above
     xlab = "t, the gap between the means in standard errors", ylab = "Density")

# A solid red line, the colour of my result, at my t, -0.53, typed from the output above.
abline(v = -0.53, col = red, lwd = 2)                   # my t, from the output above

# A dashed red line at its mirror image, +0.53. The test is two-sided, so the p-value is
# the area beyond both lines: 0.60 of the whole.
abline(v = 0.53, col = red, lwd = 2, lty = 2)           # its mirror image
