# The data file
# Open R Assignment.Rproj first, so that RStudio works inside the project folder.
# Run one line at a time: put the cursor on a line and press Ctrl+Enter.
# Printed results appear in the Console (bottom left).

# ---- Chunk "data": read the file ----

# Read the table into R and store it as d ("<-" means "store as").
# header = TRUE: the first line holds the column names. sep = "\t": the columns are separated by tabs.
# In portfolio.Rmd the path is just "days.txt", because knitting runs inside the portfolio folder.
d <- read.table("portfolio/days.txt", header = TRUE, sep = "\t")   # read the tab-separated file

# The first six rows. One row is one day.
head(d)                                                   # the first six days

# The number of rows: expect 64 days, 24 September to 26 November 2026.
nrow(d)                                                   # how many days

# ---- Extra, not in the portfolio: look around ----

# Open the table as a spreadsheet tab. Scroll it; click a column name to sort.
View(d)

# Each column's type: chr is text, int a whole number. The date is still text here.
str(d)

# The six days without any messages.
d[d$messages == 0, ]

# ---- Chunk "derive": the four worked-out columns ----

# Turn the date text into real dates, so R can compare them and find the day of the week.
d$date    <- as.Date(d$date)                                 # read the dates as dates

# The day's name ("Saturday" and so on); TRUE when it is Saturday or Sunday.
# The names come in the computer's language, so this expects an English system.
d$weekend <- weekdays(d$date) %in% c("Saturday", "Sunday")   # TRUE at weekends

# "with Wispr Flow" on or after 19 October, "before Wispr Flow" before it: plain text for now.
d$period  <- ifelse(d$date >= as.Date("2026-10-19"), "with Wispr Flow", "before Wispr Flow")

# Make period a category, with "before Wispr Flow" first so plots and tables read in time order.
d$period  <- factor(d$period, levels = c("before Wispr Flow", "with Wispr Flow"))

# Keep the rows with at least one message, all columns: the 58 days I used Claude.
u <- d[d$messages > 0, ]                  # keep only the days I used Claude

# Words per message for each of those days; round() gives the nearest whole number.
u$wpm <- round(u$words / u$messages)      # words per message, to a whole number

# Actions per message for each of those days, also to the nearest whole number.
u$apm <- round(u$actions / u$messages)    # actions per message, to a whole number

# Expect 58 days used.
nrow(u)                                   # days I used Claude

# Expect 1705 messages.
sum(d$messages)                           # all my messages

# Adding TRUE/FALSE counts the TRUEs: expect 18 weekend days.
sum(d$weekend)                            # weekend days

# The first six days I used Claude, with all nine columns. The row numbers jump from 4 to 6
# because 28 September (row 5) had no messages. On 24 September, wpm = 1857 / 24 = 77.4,
# shown as 77, and apm = 578 / 24 = 24.1, shown as 24.
head(u)                                   # the first six days used, all nine columns

# ---- Extra, not in the portfolio: check the new columns ----

# The day names R found for the first week.
weekdays(d$date[1:7])

# The first row again, now with weekend (FALSE: a Thursday) and period ("before Wispr Flow").
head(d, 1)

# round() takes an exact half to the even number: 8.5 becomes 8 (23 October's apm, 51 / 6).
round(c(8.5, 9.5))

# How many days fall in each period: expect 25 before 19 October and 39 from it.
table(d$period)
