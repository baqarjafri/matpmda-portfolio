# Getting a feel for the data
# Open R Assignment.Rproj first. Run one line at a time with Ctrl+Enter.
# Pictures appear in the Plots tab (bottom right); use its arrows to go back to earlier plots.

# ---- Set-up: the data and the worked-out columns (as in d01-the-data.R) ----
d <- read.table("portfolio/days.txt", header = TRUE, sep = "\t")
d$date    <- as.Date(d$date)
d$weekend <- weekdays(d$date) %in% c("Saturday", "Sunday")
d$period  <- ifelse(d$date >= as.Date("2026-10-19"), "with Wispr Flow", "before Wispr Flow")
d$period  <- factor(d$period, levels = c("before Wispr Flow", "with Wispr Flow"))
u <- d[d$messages > 0, ]
u$wpm <- round(u$words / u$messages)
u$apm <- round(u$actions / u$messages)

# Extra, not in the portfolio: the PDF's slim margins, which the Rmd's hidden set-up chunk
# applies before every chunk (room for the axis labels, little empty space above).
par(mar = c(4.2, 4.2, 1, 1))

# ---- Chunk "colours": each colour keeps one meaning in every figure ----
# A colour code such as "#2a78d6" gives the red, green and blue light in three pairs of
# hexadecimal digits, from 00 (none) to ff (full). Each line stores one code under a name, so the
# later chunks write col = orange, with no quotes, and orange means weekend days in every figure.

# Blue: weekdays (Figure 2), and the days in general: the observed bars, the points of the
# scatter graph and the posterior curve.
blue      <- "#2a78d6"   # weekdays, and the days in general

# Orange: weekend days (Figures 2 and 7), and 18/64, the weekends' share of the days (Figure 13).
orange    <- "#eb6834"   # weekend days

# Grey: the days up to 18 October (Figures 3 and 8), and what I compare with: the bars a Poisson
# expects, the binomial's other spikes and the prior.
grey      <- "#8a8984"   # up to 18 October, and what I compare with

# Green: the days from 19 October, with Wispr Flow (Figures 3 and 8).
green     <- "#008300"   # from 19 October, with Wispr Flow

# Purple: busy days, the second circle of the Venn diagram (Figure 7).
purple    <- "#6250d6"   # busy days

# Red: my result on a test's picture: my B, my t, my 490 weekend messages, and 5 October.
red       <- "#e34948"   # my result, marked on a test's picture

# Pink: results as extreme as mine, or more: the shaded tails of the t curve (Figure 9)
# and the spikes that make the binomial p-value (Figure 12).
pink      <- "#f4a6a5"   # results as extreme as mine, or more

# Light blue: the bars of the two histograms (Figures 4 and 11) and the shaded posterior (Figure 13).
lightblue <- "#9ec5f4"   # bars and shaded areas

# ---- Chunk "days": Figure 2, messages each day ----

# Date along the bottom, messages up the side; type = "h" draws a vertical line for each day,
# lwd = 3 makes the lines thicker, col makes weekend days orange and weekdays blue.
plot(d$date, d$messages, type = "h", lwd = 3,
     col = ifelse(d$weekend, orange, blue),               # weekends orange
     xlab = "Date", ylab = "Messages that day")           # one line per day

# A dashed (lty = 2) vertical (v) line at 19 October, my first full day with Wispr Flow.
abline(v = as.Date("2026-10-19"), lty = 2)                # the switch to Wispr Flow

# The label "Wispr Flow" at a height of 75 messages, to the right of the line (pos = 4).
text(as.Date("2026-10-19"), 75, "Wispr Flow", pos = 4)    # label the dashed line

# A key in the top left corner: a blue line for weekdays, an orange one for weekend days,
# as thick as the day lines (lwd = 3), without a box (bty = "n").
legend("topleft", c("weekday", "weekend"), col = c(blue, orange), lwd = 3, bty = "n")

# Extra, not in the portfolio: the numbers quoted with Figure 2.
median(d$messages)          # expect 24: the middle day
max(d$messages)             # expect 78, on 6 November
d$date[d$messages == 0]     # the six days without messages

# ---- Chunk "traces": Figure 3, fillers and pauses each day ----

# One solid dot (pch = 16) per day: date along the bottom, fillers and pauses up the side;
# col makes the days up to 18 October grey and the days from 19 October green.
plot(d$date, d$traces, pch = 16,
     col = ifelse(d$period == "before Wispr Flow", grey, green),   # the two periods
     xlab = "Date", ylab = "Fillers and pauses that day")  # one point per day

# The same dashed line at 19 October.
abline(v = as.Date("2026-10-19"), lty = 2)                 # the switch to Wispr Flow

# The same label, at a height of 230.
text(as.Date("2026-10-19"), 230, "Wispr Flow", pos = 4)

# A key on the right, halfway up, clear of the Wispr Flow label: grey dots before Wispr Flow,
# green dots with it.
legend("right", c("before Wispr Flow", "with Wispr Flow"),
       col = c(grey, green), pch = 16, bty = "n")

# TRUE for the 25 days before 19 October, FALSE for the rest.
early <- d$date < as.Date("2026-10-19")            # the days before the switch

# Fillers and pauses per 100 words before 19 October: expect 5.63, about 6.
100 * sum(d$traces[early]) / sum(d$words[early])   # traces per 100 words

# ---- Chunk "wpm": Figure 4, words per message with the fitted normal curve ----

# A histogram of the 58 days' words per message. freq = FALSE gives a density scale
# (total area 1), so the curve can sit on it; main = "" leaves out the title;
# col fills the bars light blue, and border = "white" draws white edges between them.
hist(u$wpm, breaks = 12, freq = FALSE, main = "", col = lightblue, border = "white",
     xlab = "Words per message that day", ylab = "Density")   # area of the bars = 1

# The whole numbers 0 to 220 along the x axis, where the curve is drawn.
x <- 0:220                                                       # 0 to 220 words

# The normal curve with the same mean and standard deviation as the 58 days, drawn on top in black.
lines(x, dnorm(x, mean = mean(u$wpm), sd = sd(u$wpm)), lwd = 2)  # the normal curve

# A dashed line at the mean.
abline(v = mean(u$wpm), lty = 2)                                 # the mean

# Expect 93.24138.
mean(u$wpm)                       # the estimated mean

# Expect 37.98167.
sd(u$wpm)                         # the estimated standard deviation

# The sd divided by the square root of 58: expect 4.987238. The estimate is 93.2 plus or minus 5.0.
sd(u$wpm) / sqrt(nrow(u))         # the standard error of the mean

# ---- Extra, not in the portfolio: another number in the write-up ----

# The share of the normal curve below zero words: expect 0.7%.
round(100 * pnorm(0, mean(u$wpm), sd(u$wpm)), 1)
