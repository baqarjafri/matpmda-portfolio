# Updating the belief I wrote down in October. Bayes with a beta prior
# In the report: analysis 3, Bayes's theorem with a beta prior (Figure 6)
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

# ---- Chunk "bayes-data": the counts ----

# The messages on the 18 weekend days, added up; d$weekend picks the weekend rows.
# Expect 490.
a  <- sum(d$messages[d$weekend])    # messages sent at weekends: 490

# The messages on the 46 weekdays: ! turns TRUE into FALSE and back. Expect 1215.
b  <- sum(d$messages[!d$weekend])   # messages sent on weekdays: 1,215

# 18 of the 64 days are weekend days: the share p would have if my messages ignored
# the calendar.
p0 <- 18 / 64                       # the weekends' share of the days

# 490 out of 1705 messages. Expect 0.2874, just above 18/64 = 0.2813.
a / (a + b)                         # the weekends' share of my messages

# ---- Chunk "bayes": Figure 6, prior and posterior ----
# Prior: Beta(3, 7), mean 3 / 10 = 0.3, the weight of about 10 messages.
# Posterior: each weekend message adds 1 to the first number, each weekday message 1 to
# the second: Beta(3 + 490, 7 + 1215) = Beta(493, 1222).

# seq() makes the values of p to draw: from 0 to 0.6 in steps of 0.001 (601 values), so
# the posterior's narrow peak comes out smooth.
p <- seq(from = 0, to = 0.6, by = 0.001)                       # values of p to draw

# The posterior as a blue line: dbeta() gives its height at each p, and type = "l" joins
# the points. Drawn first, so the y axis fits its tall peak.
plot(p, dbeta(p, 3 + a, 7 + b), type = "l", col = blue, lwd = 2,  # the posterior
     xlab = "p, the probability that a message is sent at a weekend", ylab = "Density")

# The prior, Beta(3, 7), in grey: points() with type = "l" adds a second curve to the
# same picture.
points(p, dbeta(p, 3, 7), type = "l", col = grey, lwd = 2)       # the prior

# A dashed orange line at 18/64, the weekends' share of the days.
abline(v = p0, lty = 2, col = orange)                            # 18/64

# A key in the top right corner, without a box: grey for the prior, blue for the posterior.
legend("topright", c("prior, Beta(3, 7)", "posterior"),
       col = c(grey, blue), lwd = 2, bty = "n")

# Expect 0.3.
3 / 10                                         # the prior mean

# Expect 0.2875.
(3 + a) / (10 + a + b)                         # the posterior mean

# The area to the right of 18/64 under the prior. Expect 0.514.
pbeta(p0, 3, 7, lower.tail = FALSE)            # Prob(p > 18/64) before the data

# The same under the posterior. Expect 0.713.
pbeta(p0, 3 + a, 7 + b, lower.tail = FALSE)    # Prob(p > 18/64) after the data

# ---- Chunk "bayes-whatif": a very different prior, Beta(1, 9) ----

# The posterior mean from a guess of 10% with the same weight.
# Expect 0.2863, almost the same.
(1 + a) / (10 + a + b)              # the posterior mean from a Beta(1, 9) prior

# ---- Extra, not in the portfolio: a prior that weighs more than the data ----
# Beta(3000, 7000) is "30%, and very sure": as if I had seen 10,000 imaginary messages.
# Now the prior holds the posterior mean near 0.3.
(3000 + a) / (10000 + a + b)
