# Do I take weekends off? Fisher's exact test
# Open R Assignment.Rproj first. Run one line at a time with Ctrl+Enter.

# ---- Set-up: the data and the weekend column (as in d01-the-data.R) ----
d <- read.table("portfolio/days.txt", header = TRUE, sep = "\t")
d$date    <- as.Date(d$date)
d$weekend <- weekdays(d$date) %in% c("Saturday", "Sunday")

# ---- Chunk "fisher-table": the table first ----

# Count the days in each combination: rows weekend FALSE/TRUE, columns used FALSE/TRUE.
M <- table(weekend = d$weekend, used = d$messages > 0)   # count the days in each box

# Show it. Expect: weekdays 4 without Claude, 42 with; weekend days 2 without, 16 with.
M

# Extra, not in the portfolio: the marginal totals (46 and 18 days; 6 and 58 days).
addmargins(M)

# ---- Chunk "fisher": the test ----
# H0: Prob(used | weekend) = Prob(used | weekday).  H1: they differ.  Two-sided.

# Fisher's exact test. Expect p-value = 1.
fisher.test(M)                    # two-sided unless told otherwise

# ---- Chunk "fisher-urn": checking it by hand ----

# The chance of 0 to 6 weekend days among the 6 empty days, drawn like balls from an urn
# of 18 white (weekend days) and 46 black (weekdays): dhyper(x, m, n, k).
probs <- dhyper(0:6, 18, 46, 6)   # 6 empty days from 18 weekend days and 46 weekdays

# Label each probability with its number of empty weekend days.
names(probs) <- 0:6               # how many of the 6 fall at weekends

# Show them to 3 decimals. Expect 2 (mine) to be the largest, 0.333.
round(probs, 3)

# Add every outcome no more probable than mine: the two-sided p-value by hand. Expect 1.
sum(probs[probs <= probs["2"]])   # add up the outcomes no more probable than mine (2)

# ---- Chunk "fisher-whatif": two more weekend days off ----

# A copy of the table to change.
M2 <- M                           # a copy of my table

# The weekend row becomes 4 days without Claude and 14 with.
M2["TRUE", ] <- c(4, 14)          # weekend row: 4 days without Claude, 14 with

# Show the changed table.
M2

# Run the test again and keep only the p-value. Expect 0.206: still no conclusion.
fisher.test(M2)$p.value
