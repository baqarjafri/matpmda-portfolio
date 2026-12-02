# process.R: draws Figure 1 of the portfolio, portfolio/process.png
#
# The figure shows the four steps from a prompt to a row of days.txt, and follows one
# real prompt through them: its text, its line in the session file, what extract.R
# counts in it, and its day's row. Every number is worked out here from the real files,
# with extract.R's own rules, so the figure always agrees with the dataset.
#
# Run it from the project folder: open "R Assignment.Rproj", then Source this file.

# 1. extract.R's rules: run its settings and functions only, not its reading of the logs
src <- readLines("extract/extract.R", warn = FALSE)
eval(parse(text = src[1:(grep("^october <- read.table", src) - 1)]))

SESSION <- file.path(COPY2, "C--Users-Ghulam-ClaudeCodeProjects", "56646d7c-8fd7-4991-8585-7eb193c57727.jsonl")
WHEN    <- "2026-11-21T20:43:3"          # the prompt shown, by its time (UTC, which is UK time in November)
OUT     <- "portfolio/process.png"

# 2. The prompt: its own text, words, fillers and pauses, as extract.R counts them
records <- readLines(SESSION, encoding = "UTF-8", warn = FALSE)
i <- which(grepl('"type":"user"', records, fixed = TRUE) & grepl(WHEN, records, fixed = TRUE))[1]
r <- fromJSON(records[i], simplifyVector = FALSE)
own    <- strip(gsub(PASTED, " ", own_words(strip(gsub(ATTACHED, " ", text_of(r$message$content), perl = TRUE))), perl = TRUE))
typed  <- gsub(FENCED, " ", own, perl = TRUE)
words  <- n_words(typed)
traces <- n_matches(PAUSE, typed) + n_matches(FILLER, typed)

# 3. Its actions: the tool_use blocks in Claude's replies until my next prompt
is_prompt <- function(x) {
  if (!identical(x$type, "user") || isTRUE(x$isMeta) || "tool_result" %in% block_types(x$message$content)) return(FALSE)
  t <- own_words(strip(gsub(ATTACHED, " ", text_of(x$message$content), perl = TRUE)))
  o <- strip(gsub(PASTED, " ", t, perl = TRUE))
  !(t == "" || startsWith(o, "<") || any(startsWith(o, AUTO)))
}
tools <- character(0)
for (line in records[(i + 1):length(records)]) {
  x <- fromJSON(line, simplifyVector = FALSE)
  if (isTRUE(x$isSidechain)) next
  if (is_prompt(x)) break
  if (identical(x$type, "assistant"))
    for (b in x$message$content) if (identical(b$type, "tool_use")) tools <- c(tools, b$name)
}
commands <- sum(tools %in% c("Bash", "PowerShell"))
edits    <- sum(tools %in% c("Edit", "Write", "NotebookEdit"))
others   <- length(tools) - commands - edits

# 4. Its day, and the days either side, from the dataset
when <- as.POSIXct(sub("Z$", "", r$timestamp), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
day  <- as.Date(format(when, "%Y-%m-%d", tz = "Europe/London"))
days <- read.table("portfolio/days.txt", header = TRUE)
near <- days[match(as.character(day + (-1:1)), days$date), ]

# 5. Draw it --------------------------------------------------------------------------
blue <- "#2a78d6"; pale <- "#eef4fc"; chip <- "#dbe9fb"; ink <- "#1f2328"
mid  <- "#5b6470"; faint <- "#d9dde3"; orange <- "#eb6834"; light <- "#9ec5f4"

rrect <- function(x0, y0, x1, y1, r = 1.6, col = "white", border = NA, lwd = 1.2) {
  t <- seq(0, pi / 2, length.out = 12)
  polygon(c(x1 - r + r * cos(t), x0 + r - r * sin(t), x0 + r - r * cos(t), x1 - r + r * sin(t)),
          c(y1 - r + r * sin(t), y1 - r + r * cos(t), y0 + r - r * sin(t), y0 + r - r * cos(t)),
          col = col, border = border, lwd = lwd)
}
circle <- function(x, y, r, col) {
  t <- seq(0, 2 * pi, length.out = 80); polygon(x + r * cos(t), y + r * sin(t), col = col, border = NA)
}
icon <- function(k, x, y) {                       # white pictograms inside the blue circles
  if (k == 1) {                                   # a speech bubble
    rrect(x - 2.4, y - 1.2, x + 2.4, y + 2, r = 0.8, col = "white")
    polygon(c(x - 1.2, x - 0.2, x - 1.8), c(y - 1.2, y - 1.2, y - 2.6), col = "white", border = NA)
  }
  if (k == 2) {                                   # a page with lines
    polygon(c(x - 1.9, x + 1.0, x + 1.9, x + 1.9, x - 1.9), c(y + 2.5, y + 2.5, y + 1.6, y - 2.5, y - 2.5),
            col = "white", border = NA)
    segments(x - 1.2, y + c(1.0, 0, -1.0), x + 1.2, y + c(1.0, 0, -1.0), col = blue, lwd = 1.3)
  }
  if (k == 3) {                                   # a tally: three bars of rising height
    rect(x - 2.2 + c(0, 1.6, 3.2), y - 2.2, x - 1.2 + c(0, 1.6, 3.2), y - 2.2 + c(2.2, 3.4, 4.6),
         col = "white", border = NA)
  }
  if (k == 4) {                                   # a table grid
    rect(x - 2.4, y - 2, x + 2.4, y + 2, col = "white", border = NA)
    segments(x - 2.4, y + c(0.7, -0.6), x + 2.4, y + c(0.7, -0.6), col = blue, lwd = 1)
    segments(x - 0.6, y - 2, x - 0.6, y + 2, col = blue, lwd = 1)
    rect(x - 2.4, y + 0.7, x + 2.4, y + 2, col = light, border = NA)
  }
}
txt <- function(x, y, s, cex = 0.7, col = ink, ...) text(x, y, s, cex = cex, col = col, adj = c(0, 0.5), ...)

steps <- list(
  list(title = "I send a prompt", def = c("A prompt is a message I type or", "dictate to Claude, asking it to", "do something.")),
  list(title = "Claude Code logs it", def = c("Each prompt, and each action", "Claude takes in reply, is saved", "as one line of a session file.")),
  list(title = "The script counts it", def = c("extract.R counts the prompt's", "words, its fillers and pauses,", "and the actions that follow it.")),
  list(title = "Each day is totalled", def = c("All the prompts of one UK date", "are added into one row of", "days.txt."))
)
heights <- c(32, 25, 24, 25); gap <- 3.5; head_h <- 7
H <- sum(heights) + gap * 3 + head_h + 1

png(OUT, width = 6.5, height = H * 0.065, units = "in", res = 300)
par(mar = c(0, 0, 0, 0))
plot.new(); plot.window(xlim = c(0, 100), ylim = c(0, H), asp = 1, xaxs = "i", yaxs = "i")

txt(1, H - 3.5, "What happens", cex = 0.82, col = mid, font = 2)
txt(46, H - 3.5, "One real prompt, followed through", cex = 0.82, col = mid, font = 2)

tops <- H - head_h - c(0, cumsum(heights + gap))[1:4]
cy <- tops - 5                                    # the icons' centres
segments(6, cy[1], 6, cy[4], col = light, lwd = 4)

for (k in 1:4) {
  top <- tops[k]; bot <- top - heights[k]
  circle(6, cy[k], 4.4, blue); icon(k, 6, cy[k])
  txt(12.5, cy[k] + 0.4, paste0(k, ". ", steps[[k]]$title), cex = 0.86, font = 2)
  for (j in seq_along(steps[[k]]$def)) txt(12.5, cy[k] - 5 - (j - 1) * 3.2, steps[[k]]$def[[j]], cex = 0.68, col = mid)
  arrows(40.5, cy[k], 44.5, cy[k], length = 0.05, lwd = 1.6, col = blue)
  rrect(46, bot, 99, top, r = 2, col = pale)

  if (k == 1) {                                   # the prompt, with its fillers in orange
    txt(48.5, top - 3.4, paste0("My prompt, ", format(when, "%e %B %Y, %H:%M", tz = "Europe/London")),
        cex = 0.66, col = mid, font = 2)
    rrect(48.5, bot + 2.5, 96.5, top - 6.2, r = 2.2, col = "white", border = light)
    wrapped <- strwrap(typed, width = 60)
    for (j in seq_along(wrapped)) {
      y <- top - 9.4 - (j - 1) * 2.75; x <- 50.5
      for (w in strsplit(wrapped[j], " ", fixed = TRUE)[[1]]) {
        filler <- grepl("^(um+|uh+|erm)\\W*$", w, ignore.case = TRUE)
        txt(x, y, w, cex = 0.6, col = if (filler) orange else ink, font = if (filler) 2 else 1)
        x <- x + strwidth(paste0(w, " "), cex = 0.6, font = if (filler) 2 else 1)
      }
    }
  }
  if (k == 2) {                                   # its line among the lines of the session file
    txt(48.5, top - 3.4, "Its session file, one record per line", cex = 0.66, col = mid, font = 2)
    rrect(48.5, bot + 2, 96.5, top - 6, r = 1.2, col = "white", border = faint)
    ys <- top - 8.6 - (0:5) * 2.75
    rect(50.5, ys[1] - 0.6, 88.5, ys[1] + 0.6, col = faint, border = NA)
    rect(50.5, ys[6] - 0.6, 80.5, ys[6] + 0.6, col = faint, border = NA)
    rect(49.3, ys[2] - 1.25, 95.7, ys[2] + 1.25, col = chip, border = NA)
    text(50.5, ys[2], sprintf('{"type": "%s", "timestamp": "%sZ", ...}', r$type, substr(r$timestamp, 1, 19)),
         adj = c(0, 0.5), family = "mono", cex = 0.48, col = ink, font = 2)
    for (j in 3:5) text(50.5, ys[j], '{"type": "assistant", ... "tool_use" ...}',
                        adj = c(0, 0.5), family = "mono", cex = 0.48, col = "#9aa1ab")
    txt(87, ys[4], paste(length(tools), "actions"), cex = 0.6, col = blue, font = 2)
  }
  if (k == 3) {                                   # the three counts
    lab <- c(words, traces, length(tools)); cx <- c(48.5, 65, 81.5)
    sub <- c("words", if (traces == 1) "filler or pause" else "fillers and pauses", "actions")
    for (j in 1:3) {
      rrect(cx[j], bot + 7.6, cx[j] + 15, top - 2.6, r = 1.8, col = "white", border = light)
      text(cx[j] + 7.5, top - 7.2, lab[j], font = 2, cex = 1.2, col = c(blue, orange, blue)[j])
      text(cx[j] + 7.5, bot + 10.2, sub[j], cex = 0.6, col = ink)
    }
    txt(48.5, bot + 4.6, "The filler is the orange word in the prompt.", cex = 0.58, col = mid)
    txt(48.5, bot + 1.9, sprintf("The actions are %d commands, %d file edits and %d others.", commands, edits, others),
        cex = 0.58, col = mid)
  }
  if (k == 4) {                                   # its day's row, between its neighbours
    txt(48.5, top - 3.4, "days.txt, one row per day", cex = 0.66, col = mid, font = 2)
    xs <- c(50, 62, 71.5, 79.5, 86.5)
    rrect(48.5, bot + 4.4, 96.5, top - 6, r = 1.2, col = "white", border = faint)
    for (j in 1:5) text(xs[j], top - 8.4, names(days)[j], adj = c(0, 0.5), family = "mono", cex = 0.45, col = mid)
    for (j in 1:3) {
      y <- top - 11.4 - (j - 1) * 2.9
      if (j == 2) rect(49.3, y - 1.3, 95.7, y + 1.3, col = chip, border = NA)
      for (m in 1:5) text(xs[m], y, near[j, m], adj = c(0, 0.5), family = "mono", cex = 0.52,
                          col = if (j == 2) ink else "#9aa1ab", font = if (j == 2) 2 else 1)
    }
    txt(48.5, bot + 2.2, sprintf("My prompt is 1 of the %d messages counted on %s.", near$messages[2],
                                 trimws(format(day, "%e %B"))), cex = 0.6, col = mid)
  }
}
dev.off()
cat("written:", OUT, "| words", words, "| fillers and pauses", traces, "| actions", length(tools), "\n")
