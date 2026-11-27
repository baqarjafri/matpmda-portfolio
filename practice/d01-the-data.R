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

# "from 19 Oct" on or after 19 October, "to 18 Oct" before: plain text for now.
d$period  <- ifelse(d$date >= as.Date("2026-10-19"), "from 19 Oct", "to 18 Oct")

# Make period a category, with "to 18 Oct" first so plots and tables read in time order.
d$period  <- factor(d$period, levels = c("to 18 Oct", "from 19 Oct"))   # earlier first

# Keep the rows with at least one message, all columns: the 58 days I used Claude.
u <- d[d$messages > 0, ]          # keep only the days I used Claude

# Words per message for each of those days.
u$wpm <- u$words / u$messages     # words per message on each day

# Actions per message for each of those days.
u$apm <- u$actions / u$messages   # actions per message on each day

# Expect 58 days used.
nrow(u)                           # days I used Claude

# Expect 1705 messages.
sum(d$messages)                   # all my messages

# Adding TRUE/FALSE counts the TRUEs: expect 18 weekend days.
sum(d$weekend)                    # weekend days

# ---- Extra, not in the portfolio: check the new columns ----

# The day names R found for the first week.
weekdays(d$date[1:7])

# The first row again, now with weekend (FALSE: a Thursday) and period ("to 18 Oct").
head(d, 1)

# The first day I used Claude: wpm = 1857 / 24 = 77.4 and apm = 578 / 24 = 24.1.
head(u[, c("date", "messages", "words", "actions", "wpm", "apm")], 1)

# How many days fall in each period: expect 25 before 19 October and 39 from it.
table(d$period)
