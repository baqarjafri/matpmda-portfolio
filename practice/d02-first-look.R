# Getting a feel for the data
# Open R Assignment.Rproj first. Run one line at a time with Ctrl+Enter.
# Pictures appear in the Plots tab (bottom right); use its arrows to go back to earlier plots.

# ---- Set-up: the data and the worked-out columns (as in d01-the-data.R) ----
d <- read.table("portfolio/days.txt", header = TRUE, sep = "\t")
d$date    <- as.Date(d$date)
d$weekend <- weekdays(d$date) %in% c("Saturday", "Sunday")
d$period  <- ifelse(d$date >= as.Date("2026-10-19"), "from 19 Oct", "to 18 Oct")
d$period  <- factor(d$period, levels = c("to 18 Oct", "from 19 Oct"))
u <- d[d$messages > 0, ]
u$wpm <- u$words / u$messages
u$apm <- u$actions / u$messages

# Extra, not in the portfolio: the PDF's slim margins, which the Rmd's hidden set-up chunk
# applies before every chunk (room for the axis labels, little empty space above).
par(mar = c(4.2, 4.2, 1, 1))

# ---- Chunk "days": Figure 1, messages each day ----

# Date along the bottom, messages up the side; type = "h" draws a vertical line for each day,
# lwd = 3 makes the lines thicker, col makes weekend days red and the rest black.
plot(d$date, d$messages, type = "h", lwd = 3,
     col = ifelse(d$weekend, "red", "black"),            # weekends in red
     xlab = "Date", ylab = "Messages that day")           # one line per day

# A dashed (lty = 2) vertical (v) line at 19 October, my first full day with Wispr Flow.
abline(v = as.Date("2026-10-19"), lty = 2)                # the switch to Wispr Flow

# The label "Wispr Flow" at a height of 75 messages, to the right of the line (pos = 4).
text(as.Date("2026-10-19"), 75, "Wispr Flow", pos = 4)    # label the dashed line

# Extra, not in the portfolio: the numbers quoted with Figure 1.
median(d$messages)          # expect 24: the middle day
max(d$messages)             # expect 78, on 6 November
d$date[d$messages == 0]     # the six days without messages

# ---- Chunk "traces": Figure 2, fillers and pauses each day ----

# One solid dot (pch = 16) per day: date along the bottom, fillers and pauses up the side.
plot(d$date, d$traces, pch = 16,
     xlab = "Date", ylab = "Fillers and pauses that day")  # one point per day

# The same dashed line at 19 October.
abline(v = as.Date("2026-10-19"), lty = 2)                 # the switch to Wispr Flow

# The same label, at a height of 230.
text(as.Date("2026-10-19"), 230, "Wispr Flow", pos = 4)

# TRUE for the 25 days before 19 October, FALSE for the rest.
early <- d$date < as.Date("2026-10-19")            # the days before the switch

# Fillers and pauses per 100 words before 19 October: expect 5.63, about 6.
100 * sum(d$traces[early]) / sum(d$words[early])   # traces per 100 words

# ---- Chunk "wpm": Figure 3, words per message with the fitted normal curve ----

# A histogram of the 58 days' words per message. freq = FALSE gives a density scale
# (total area 1), so the curve can sit on it; main = "" leaves out the title.
hist(u$wpm, breaks = 12, freq = FALSE, main = "",
     xlab = "Words per message that day", ylab = "Density")   # area of the bars = 1

# The whole numbers 0 to 220 along the x axis, where the curve is drawn.
x <- 0:220                                                       # 0 to 220 words

# The normal curve with the same mean and standard deviation as the 58 days, drawn on top.
lines(x, dnorm(x, mean = mean(u$wpm), sd = sd(u$wpm)), lwd = 2)  # the normal curve

# A dashed line at the mean.
abline(v = mean(u$wpm), lty = 2)                                 # the mean

# Expect 93.28577.
mean(u$wpm)                       # the estimated mean

# Expect 38.02658.
sd(u$wpm)                         # the estimated standard deviation

# The sd divided by the square root of 58: expect 4.993135. The estimate is 93.3 plus or minus 5.0.
sd(u$wpm) / sqrt(nrow(u))         # the standard error of the mean

# ---- Extra, not in the portfolio: another number in the write-up ----

# The share of the normal curve below zero words: expect 0.7%.
round(100 * pnorm(0, mean(u$wpm), sd(u$wpm)), 1)
