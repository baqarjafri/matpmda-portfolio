# On days my messages are longer, does Claude do more for each one? Linear regression
# In the report: analysis 6, linear regression (Figures 10 and 11)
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

# Extra, not in the portfolio: the unusual day. Expect one message of 171 words and 210
# actions: the message that started my agentic experiment of more than 13 hours.
u[u$date == as.Date("2026-10-05"), c("date", "messages", "wpm", "apm")]

# ---- Chunk "reg-plot": Figure 10, the scatter graph first ----

# The rule: leave out days with a single message, because one message cannot give a steady
# daily average. wanted is TRUE on each day with more than one message: 57 of the 58 days,
# all but 5 October. The lecturer used the same name in his regression handout:
# wanted <- views < 4000.
wanted <- u$messages > 1                          # TRUE on days with two or more messages

# Fit the least-squares line through those 57 days: apm as a function of wpm.
fit <- lm(apm ~ wpm, data = u[wanted, ])          # the straight line through those 57 days

# The scatter graph: apm up the side, wpm along the bottom, solid blue dots. ylim keeps the
# y axis from 0 to 70, so the 57 days fill the graph.
plot(apm ~ wpm, data = u[wanted, ], pch = 16, col = blue, ylim = c(0, 70),
     xlab = "Words per message that day",
     ylab = "Actions per message that day")       # one point per day

# The fitted line, drawn across the graph from its intercept and slope.
abline(fit, lwd = 2)                              # the fitted line

# An arrow at 171 words, pointing off the top: 5 October, whose 210 actions are far above.
arrows(171, 60, 171, 70, length = 0.1)            # 5 October: 210 actions, far above

# Its label, to the left of the arrow (pos = 2).
text(171, 65, "5 October, left out", pos = 2)     # label the arrow

# ---- Chunk "reg": the test ----
# For the line apm = alpha + beta x wpm (alpha the intercept, beta the slope):
# H0: beta = 0.  H1: beta is not 0.  Two-sided.

# The full report. Read the (Intercept) row: 5.04, Std. Error 3.63, p 0.17. Read the wpm
# row: slope 0.172, Std. Error 0.0367, t 4.69, p 1.82e-05. Multiple R-squared: expect 0.2861.
summary(fit)                          # the slope, its standard error and its p-value

# Extra: the range of my days, outside which the line should not be used. Expect 10 to 200.
range(u$wpm[wanted])

# ---- Chunk "reg-resid": Figure 11, the four regression syndromes ----

# Two pictures side by side.
par(mfrow = c(1, 2))                                    # two plots side by side

# The residuals (each day's miss from the line) in date order, as solid blue dots: look
# for a pattern over time.
plot(residuals(fit), pch = 16, col = blue,
     xlab = "Day (in date order)", ylab = "Residual")   # one point per day

# A dashed horizontal (h) line at zero: a day on it would sit exactly on the fitted line.
abline(h = 0, lty = 2)                                  # zero: an exact fit

# Their histogram, light blue bars with white edges: look for two humps.
hist(residuals(fit), main = "", col = lightblue, border = "white",
     xlab = "Residual", ylab = "Number of days")        # the spread of the residuals

# Extra: back to one picture at a time.
par(mfrow = c(1, 1))

# ---- Chunk "reg-whatif": 5 October put back in ----

# The same kind of line, through all 58 days, 5 October included.
fitall <- lm(apm ~ wpm, data = u)               # the line through all 58 days

# The full report on that line. Expect the intercept -7.41 (p 0.39) and the slope 0.338
# (about twice 0.172), Std. Error 0.0855, p 0.0002. Multiple R-squared: expect 0.2186.
summary(fitall)                                 # its slope and intercept

# Extra: where that line crosses zero actions. Expect about 22 words per message.
-coef(fitall)[1] / coef(fitall)[2]
