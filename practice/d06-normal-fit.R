# How long is a typical message? Normal fit and estimated mean
# In the report: analysis 4, normal fit and estimated mean (Figure 7)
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

# ==== Analysis 4: how long is a typical message? ====

# ---- Chunk "wpm": Figure 7, words per message with the fitted normal curve ----

# A histogram of the 58 days' words per message. freq = FALSE gives a density scale
# (total area 1), so the curve can sit on it; main = "" leaves out the title;
# col fills the bars light blue, and border = "white" draws white edges between them.
hist(u$wpm, breaks = 12, freq = FALSE, main = "", col = lightblue, border = "white",
     xlab = "Words per message that day", ylab = "Density")   # area of the bars = 1

# The whole numbers 0 to 220 along the x axis, where the curve is drawn.
x <- 0:220                                                       # 0 to 220 words

# The normal curve with the same mean and standard deviation as the 58 days, drawn on top
# in black. points() adds to the histogram already drawn, and type = "l" joins the points
# into a line. The lecturer's 25 November mock answer draws its curve the same way:
# points(x, dnorm(...), type = 'l').
points(x, dnorm(x, mean(u$wpm), sd(u$wpm)), type = "l", lwd = 2)  # the normal curve

# A dashed line at the mean.
abline(v = mean(u$wpm), lty = 2)                                 # the mean

# Expect 93.24138.
mean(u$wpm)                       # the estimated mean

# Expect 37.98167.
sd(u$wpm)                         # the estimated standard deviation

# The sd divided by the square root of 58: expect 4.987238.
# The estimate is 93.2 plus or minus 5.0.
sd(u$wpm) / sqrt(nrow(u))         # the standard error of the mean
