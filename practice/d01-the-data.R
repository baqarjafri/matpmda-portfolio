# The data file
# Lesson 1 of the guide. In the report: section 2, the data, chunks "data", "row", "column" and "derive"
# Open R Assignment.Rproj first, so that RStudio works inside the project folder.
# Run one line at a time: put the cursor on a line and press Ctrl+Enter.
# Printed results appear in the Console (bottom left).

# ---- Chunk "data": read the file ----

# Read the table into R and store it as d ("<-" means "store as").
# header = TRUE: the first line holds the column names. With no sep, R splits each line
# wherever there is white space, and the tabs between the columns count as white space.
# In portfolio.Rmd the path is just "days.txt", because knitting runs inside the portfolio
# folder.
d <- read.table("portfolio/days.txt", header = TRUE)   # read the file: one row per day

# The first six rows. One row is one day.
head(d)                                       # the first six days

# The number of rows: expect 64 days, 24 September to 26 November 2026.
nrow(d)                                       # how many days: 64

# ---- Chunk "row": one row ----

# d[1, ] means row 1, all columns: the comma separates rows (before it) from columns
# (after it), and nothing after the comma means every column. Expect 24 September:
# 24 messages, 1857 words, 578 actions, 122 voice traces.
d[1, ]                                        # row 1 only: one day

# ---- Chunk "column": one column ----

# d$messages is the column called messages: 64 numbers, one for each day, in date order.
d$messages                                    # one column: one value for each day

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

# >= asks "on or after?" of every date in turn: TRUE from 19 October, my first full day
# with Wispr Flow, and FALSE before it. The TRUE/FALSE answers become the column wispr.
# The lecturer does the same in his portfolio video: free <- a$cost <= 0.01.
d$wispr   <- d$date >= as.Date("2026-10-19")                 # TRUE from 19 October

# Keep the rows with at least one message, all columns: the 58 days I used Claude.
u <- d[d$messages > 0, ]                  # keep only the days I used Claude

# Words per message for each of those days; round() gives the nearest whole number.
u$wpm <- round(u$words / u$messages)      # words per message, to a whole number

# Actions per message for each of those days, also to the nearest whole number.
u$apm <- round(u$actions / u$messages)    # actions per message, to a whole number

# Expect 58 days used.
nrow(u)                                   # days I used Claude: 58

# The first six days I used Claude, with all nine columns. The row numbers jump from 4 to 6
# because 28 September (row 5) had no messages. On 24 September, wpm = 1857 / 24 = 77.4,
# shown as 77, and apm = 578 / 24 = 24.1, shown as 24. wispr is FALSE on all six: they
# are all before 19 October.
head(u)                                   # the first six days used, all nine columns

# ---- Extra, not in the portfolio: check the new columns ----

# Expect 1705 messages.
sum(d$messages)                           # all my messages

# Adding TRUE/FALSE counts the TRUEs: expect 18 weekend days.
sum(d$weekend)                            # weekend days

# The day names R found for the first week.
weekdays(d$date[1:7])

# The first row again, now with weekend (FALSE: a Thursday) and wispr (FALSE: before
# 19 October).
head(d, 1)

# round() takes an exact half to the even number: 8.5 becomes 8 (23 October's apm, 51 / 6).
round(c(8.5, 9.5))

# How many days fall on each side of 19 October: expect 25 FALSE (before) and 39 TRUE
# (from it).
table(d$wispr)

# ! means "not": it turns TRUE into FALSE and FALSE into TRUE. Expect 25 days before
# 19 October.
sum(!d$wispr)                             # days before Wispr Flow
