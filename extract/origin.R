# Draws portfolio/origin.jpg, the picture of where the data come from.
# Run from the project folder: Rscript extract/origin.R

blue <- "#2a78d6"                                   # the colour of the days in the portfolio
jpeg("portfolio/origin.jpg", width = 7.5, height = 2.3, units = "in",
     res = 200, quality = 95, pointsize = 12)       # a small picture, 1500 by 460 pixels
par(mar = c(0, 0, 0, 0))                            # no margins
plot(0, type = "n", xlim = c(0, 10), ylim = c(0, 3),
     axes = FALSE, xlab = "", ylab = "")            # an empty canvas

title <- c("Me", "Claude Code", "Session logs", "extract.R", "days.txt")
body  <- c("I type or dictate\nmy messages",
           "desktop app\nand Cursor;\nit replies\nwith actions",
           "on my laptop:\neach message\nand action,\nwith its time",
           "reads the logs\nand totals\neach day",
           "64 rows,\none per day")
left <- seq(0.05, by = 2.02, length.out = 5)        # left edge of each box
w    <- 1.72                                        # box width

for (i in 1:5) {
  last <- i == 5                                    # the dataset box is filled blue
  rect(left[i], 0.3, left[i] + w, 2.7, border = blue, lwd = 2,
       col = if (last) blue else "#eef4fc")
  text(left[i] + w / 2, 2.3, title[i], font = 2, cex = 1,
       col = if (last) "white" else "black")        # the box's name
  text(left[i] + w / 2, 1.3, body[i], cex = 0.85,
       col = if (last) "white" else "black")        # what happens there
}
for (i in 1:4) {                                    # an arrow from each box to the next
  arrows(left[i] + w + 0.04, 1.5, left[i + 1] - 0.04, 1.5,
         length = 0.08, lwd = 2, col = "grey30")
}
dev.off()
