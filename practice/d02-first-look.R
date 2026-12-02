# Getting a feel for the data
# Lesson 2 of the guide. In the report: section 3, a first look, chunks "colours", "days" (Figure 2) and "voice-traces" (Figure 3)
# Open R Assignment.Rproj first. Run one line at a time with Ctrl+Enter.
# Pictures appear in the Plots tab (bottom right); use its arrows to go back to earlier
# plots.

# ---- Set-up: the data and the worked-out columns (as in d01-the-data.R) ----
d <- read.table("portfolio/days.txt", header = TRUE)   # read the file: one row per day
d$date    <- as.Date(d$date)                                 # read the dates as dates
d$weekend <- weekdays(d$date) %in% c("Saturday", "Sunday")   # TRUE at weekends
d$wispr   <- d$date >= as.Date("2026-10-19")                 # TRUE from 19 October
u <- d[d$messages > 0, ]                  # keep only the days I used Claude
u$wpm <- round(u$words / u$messages)      # words per message, to a whole number
u$apm <- round(u$actions / u$messages)    # actions per message, to a whole number

# Extra, not in the portfolio: the PDF's slim margins, which the Rmd's hidden set-up chunk
# applies before every chunk (room for the axis labels, little empty space above).
par(mar = c(4.2, 4.2, 1, 1))

# ---- Chunk "colours": each colour keeps one meaning in every figure ----
# A colour code such as "#2a78d6" gives the red, green and blue light in three pairs of
# hexadecimal digits, from 00 (none) to ff (full). Each line stores one code under a name,
# so the later chunks write col = orange, with no quotes, and orange means weekend days in
# every figure.

# Blue: weekdays (Figure 2), and the days in general: the observed bars (Figure 4), the
# posterior (Figure 6), and the points of the scatter graph and the residuals
# (Figures 10 and 11).
blue      <- "#2a78d6"   # weekdays, and the days in general

# Orange: weekend days (Figure 2), and 18/64, the weekends' share of the days (Figure 6).
orange    <- "#eb6834"   # weekend days

# Grey: the days before Wispr Flow (Figure 3), and what I compare with: the points a
# Poisson expects (Figure 4) and the prior (Figure 6).
grey      <- "#8a8984"   # before Wispr Flow, and what I compare with

# Green: the days with Wispr Flow, from 19 October (Figure 3). The boxes of Figure 8 use
# R's own paler named colours instead, "grey85" and "lightgreen".
green     <- "#008300"   # with Wispr Flow

# Red: my result on a test's picture: my B (Figure 5), and my t with its mirror image
# (Figure 9).
red       <- "#e34948"   # my result, marked on a test's picture

# Light blue: the bars of the two histograms (Figures 7 and 11).
lightblue <- "#9ec5f4"   # the bars of a histogram

# ---- Chunk "days": Figure 2, messages each day ----

# Date along the bottom, messages up the side; type = "h" draws a vertical line for each
# day, lwd = 3 makes the lines thicker, col makes weekend days orange and weekdays blue.
plot(d$date, d$messages, type = "h", lwd = 3,
     col = ifelse(d$weekend, orange, blue),               # weekends orange
     xlab = "Date", ylab = "Messages that day")           # one line per day

# A key in the top left corner: a blue line for weekdays, an orange one for weekend days,
# as thick as the day lines (lwd = 3), without a box (bty = "n").
legend("topleft", c("weekday", "weekend"), col = c(blue, orange), lwd = 3, bty = "n")

# Extra, not in the portfolio: the numbers quoted with Figure 2.
median(d$messages)          # expect 24: the middle day
max(d$messages)             # expect 78, on 6 November
d$date[d$messages == 0]     # the six days without messages

# ---- Chunk "voice-traces": Figure 3, fillers and pauses each day ----
# Wispr Flow: on the evening of 18 October I began dictating with Wispr Flow, which turns
# my speech into clean written text, without the fillers and broken-off phrases.

# One solid dot (pch = 16) per day: date along the bottom, fillers and pauses up the side.
# d$wispr is already TRUE or FALSE, so ifelse() can use it as its test: green where it is
# TRUE (from 19 October), grey where it is FALSE (before).
plot(d$date, d$voice_traces, pch = 16,
     col = ifelse(d$wispr, green, grey),                   # green with Wispr Flow
     xlab = "Date", ylab = "Fillers and pauses that day")  # one point per day

# A dashed (lty = 2) vertical (v) line at 19 October, my first full day with Wispr Flow.
abline(v = as.Date("2026-10-19"), lty = 2)                 # the switch to Wispr Flow

# The label "Wispr Flow" at a height of 230, to the right of the line (pos = 4).
text(as.Date("2026-10-19"), 230, "Wispr Flow", pos = 4)    # label the dashed line

# A key on the right, halfway up, clear of the Wispr Flow label: grey dots before Wispr
# Flow, green dots with it.
legend("right", c("before Wispr Flow", "with Wispr Flow"),
       col = c(grey, green), pch = 16, bty = "n")

# Fillers and pauses per 100 words before 19 October: expect 5.63, about 6.
# ! means "not", so !d$wispr is TRUE on the 25 days before 19 October, and
# d$voice_traces[!d$wispr] keeps the voice traces of those days only (the lecturer's
# a$used[!free]).
100 * sum(d$voice_traces[!d$wispr]) / sum(d$words[!d$wispr])   # before: per 100 words

# Extra, not in the portfolio: the same from 19 October, without the !. Expect 0.09.
100 * sum(d$voice_traces[d$wispr]) / sum(d$words[d$wispr])     # with Wispr Flow: per 100 words
