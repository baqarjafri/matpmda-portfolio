# process.R: draws Figure 1 of the portfolio, portfolio/process.png
#
# The figure follows one real prompt through the three steps the report describes: the logs
# (the prompt's line in its session file, with the records of the actions that follow it),
# the script (what extract.R counts in the prompt) and the result (its day's row in days.txt).
# Every number is worked out here from the real files, with extract.R's own rules, so the
# figure always agrees with the dataset.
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

# 5. The records the figure shows, by their line in the session file
nxt  <- i + which(vapply(records[(i + 1):length(records)], function(l) is_prompt(fromJSON(l, simplifyVector = FALSE)), TRUE))[1]
acts <- which(grepl('"type":"tool_use"', records[(i + 1):(nxt - 1)], fixed = TRUE)) + i
res1 <- acts[1] + which(grepl('"type":"tool_result"', records[(acts[1] + 1):(acts[2] - 1)], fixed = TRUE))[1]
rec  <- function(k) fromJSON(records[k], simplifyVector = FALSE)
short <- function(id) paste0(substr(id, 1, 8), "\u2026")
a1 <- rec(acts[1]); t1 <- rec(res1); a2 <- rec(acts[2]); np <- rec(nxt)

# The prompt's text, split at the fillers and pauses the script counts
content <- r$message$content
bare <- function(p) sub("(*UCP)", "", p, fixed = TRUE)
hits <- gregexpr(paste0("(*UCP)(?:", bare(FILLER), "|", bare(PAUSE), ")"), content, perl = TRUE)[[1]]
pieces <- list(); at <- 1
if (hits[1] > 0) for (h in seq_along(hits)) {
  s <- hits[h]; e <- s + attr(hits, "match.length")[h] - 1
  pieces <- c(pieces, list(list(substr(content, at, s - 1), "hl")), list(list(substr(content, s, e), "um")))
  at <- e + 1
}
pieces <- c(pieces, list(list(substr(content, at, nchar(content)), "hl")))

S <- function(t, k = "code") list(t, k)      # k: code, dim, hl (read by the script), um (filler), skip
lines <- list(
  list(n = i, tag = "my prompt", tagk = "blue", segs = c(list(
    S(paste0('{"parentUuid":"', short(r$parentUuid), '", \u2026 ')), S('"type":"user"', "hl"),
    S(', "message":{"role":"user", '), S('"content":"', "hl")), pieces, list(S('"', "hl"),
    S(paste0('}, "uuid":"', short(r$uuid), '", ')), S(paste0('"timestamp":"', r$timestamp, '"'), "hl"),
    S(', \u2026 "origin":{"kind":"human"}, \u2026}')))),
  list(n = c(i + 1, acts[1] - 1), gap = sprintf("%d records that are neither a prompt nor an action", acts[1] - 1 - i)),
  list(n = acts[1], tag = "action 1", tagk = "chip", segs = list(
    S(paste0('{"parentUuid":"', short(a1$parentUuid), '", \u2026 "message":{\u2026 "content":[{')), S('"type":"tool_use"', "hl"),
    S(', \u2026 '), S(paste0('"name":"', a1$message$content[[1]]$name, '"'), "hl"),
    S(paste0(', \u2026}], \u2026}, \u2026 "type":"assistant", \u2026 "timestamp":"', a1$timestamp, '", \u2026}')))),
  list(n = res1, tag = "its result", tagk = "grey", segs = list(
    S(paste0('{"parentUuid":"', short(t1$parentUuid), '", \u2026 "type":"user", "message":{"role":"user", "content":[{\u2026 ')),
    S('"type":"tool_result"', "skip"), S(paste0(', \u2026}]}, \u2026 "timestamp":"', t1$timestamp, '", \u2026}')))),
  list(n = c(res1 + 1, acts[2] - 1), gap = sprintf("%d more records that are neither", acts[2] - 1 - res1)),
  list(n = acts[2], tag = "action 2", tagk = "chip", segs = list(
    S(paste0('{"parentUuid":"', short(a2$parentUuid), '", \u2026 "message":{\u2026 "content":[{')), S('"type":"tool_use"', "hl"),
    S(', \u2026 '), S(paste0('"name":"', a2$message$content[[1]]$name, '"'), "hl"),
    S(paste0(', \u2026}], \u2026}, \u2026 "type":"assistant", \u2026 "timestamp":"', a2$timestamp, '", \u2026}')))),
  list(n = c(acts[2] + 1, nxt - 1), gap = sprintf("actions 3 to %d, each followed by its result", length(tools))),
  list(n = nxt, tag = "my next prompt", tagk = "blue", segs = list(
    S(paste0('{"parentUuid":"', short(np$parentUuid), '", \u2026 ')), S('"type":"user"', "hl"),
    S(', "message":{"role":"user", "content":"\u2026"}, \u2026 '),
    S(paste0('"timestamp":"', np$timestamp, '"'), "hl"), S(', \u2026}')))
)

# 6. Draw it --------------------------------------------------------------------------
# Colours: the report's blue and orange, with greys for structure
blue <- "#2a78d6"; pale <- "#eef4fc"; chip <- "#dbe9fb"; ink <- "#1f2328"; mid <- "#5b6470"
grey <- "#8c959f"; rule <- "#d9dde3"; orange <- "#eb6834"; paper <- "#f6f8fa"; hlbg <- "#d6e6fa"

W <- 6.5; H <- 2427 / 300
png(OUT, width = W, height = H, units = "in", res = 300, type = "cairo", family = "Arial", pointsize = 10)
par(mar = c(0, 0, 0, 0))
plot.new(); plot.window(xlim = c(0, W), ylim = c(0, H), xaxs = "i", yaxs = "i")
MONO <- "Consolas"; cexc <- 0.84
cw <- strwidth("M", family = MONO, cex = cexc); lh <- 0.152

rrect <- function(x0, y0, x1, y1, r = 0.06, col = "white", border = NA, lwd = 1) {
  t <- seq(0, pi / 2, length.out = 10)
  polygon(c(x1 - r + r * cos(t), x0 + r - r * sin(t), x0 + r - r * cos(t), x1 - r + r * sin(t)),
          c(y1 - r + r * sin(t), y1 - r + r * cos(t), y0 + r - r * sin(t), y0 + r - r * cos(t)),
          col = col, border = border, lwd = lwd)
}
L <- function(x, y, s, cex = 0.9, col = ink, font = 1, adj = c(0, 0.5), ...) text(x, y, s, cex = cex, col = col, font = font, adj = adj, ...)
header <- function(y, k, name, rest) {
  symbols(0.14, y, circles = 0.11, inches = FALSE, add = TRUE, bg = blue, fg = NA)
  L(0.14, y, k, cex = 0.95, col = "white", font = 2, adj = c(0.5, 0.5))
  L(0.33, y, name, cex = 1.05, font = 2)
  L(0.33 + strwidth(name, cex = 1.05, font = 2) + 0.07, y, rest, cex = 1.05, col = mid)
}
arrow_down <- function(x, y0, y1, col = blue) arrows(x, y0, x, y1, length = 0.07, lwd = 1.6, col = col)

# Wrap a list of segments into rows of at most ncol characters, breaking at spaces
wrap_segs <- function(segs, ncol, ncol2 = ncol) {
  txt <- paste(vapply(segs, `[[`, "", 1), collapse = "")
  kind <- rep(vapply(segs, `[[`, "", 2), nchar(vapply(segs, `[[`, "", 1)))
  ch <- strsplit(txt, "")[[1]]; rows <- list(); s <- 1
  while (s <= length(ch)) {
    nc <- if (length(rows)) ncol2 else ncol
    e <- min(s + nc - 1, length(ch))
    if (e < length(ch)) { sp <- which(ch[s:e] == " "); if (length(sp)) e <- s + max(sp) - 1 }
    rows <- c(rows, list(list(ch = ch[s:e], kind = kind[s:e]))); s <- e + 1
  }
  rows
}
draw_row <- function(row, x0, y) {
  runs <- rle(row$kind); end <- cumsum(runs$lengths); start <- end - runs$lengths + 1
  for (j in seq_along(runs$values)) {
    k <- runs$values[j]; s <- paste(row$ch[start[j]:end[j]], collapse = "")
    x <- x0 + (start[j] - 1) * cw
    if (k %in% c("hl", "um")) rect(x, y - lh * 0.46, x + nchar(s) * cw, y + lh * 0.46, col = hlbg, border = NA)
    col <- switch(k, code = mid, dim = grey, hl = ink, um = orange, skip = grey)
    text(x, y, s, family = MONO, cex = cexc, col = col, adj = c(0, 0.5), font = if (k == "um") 2 else 1)
  }
}

# ---- Band 1: the logs ----------------------------------------------------------------
y <- H - 0.17
header(y, "1", "The logs:", "my prompt's line in its session file, as saved")
top <- y - 0.2; gut <- 0.66; tagw <- 1.12
x0 <- gut + 0.1; ncol <- floor((W - x0 - tagw - 0.1) / cw); ncol2 <- floor((W - x0 - 0.14) / cw)
wrapped <- lapply(lines, function(l) if (is.null(l$gap)) wrap_segs(l$segs, ncol, ncol2) else NULL)
nrows <- sum(vapply(seq_along(lines), function(k) if (is.null(lines[[k]]$gap)) length(wrapped[[k]]) else 1L, 1L))
tabh <- 0.27; padv <- 0.07; recgap <- 0.07
bot <- top - tabh - 2 * padv - nrows * lh - (length(lines) - 1) * recgap
rrect(0.02, bot, W - 0.02, top, col = paper, border = rule)
rect(0.02, top - tabh, W - 0.02, top - tabh, border = rule)
L(0.14, top - tabh / 2, basename(SESSION), cex = 0.86, col = ink, family = MONO)
L(W - 0.12, top - tabh / 2, sprintf("line %s of %s \u00b7 long fields shortened with \u2026", format(i, big.mark = ","), format(length(records), big.mark = ",")),
  cex = 0.8, col = mid, adj = c(1, 0.5))
rect(0.02, bot, gut, top - tabh, col = "#eef0f3", border = NA)
yy <- top - tabh - padv - lh / 2
for (k in seq_along(lines)) {
  l <- lines[[k]]
  if (!is.null(l$gap)) {
    L(gut - 0.07, yy, sprintf("%d\u2013%d", l$n[1], l$n[2]), cex = 0.72, col = grey, family = MONO, adj = c(1, 0.5))
    L(x0, yy, l$gap, cex = 0.82, col = grey, font = 3)
    yy <- yy - lh - recgap; next
  }
  rows <- wrapped[[k]]
  if (l$tagk == "blue") rect(0.02, yy - (length(rows) - 0.5) * lh - 0.02, W - 0.02, yy + lh / 2 + 0.02, col = "#e3eefc", border = NA)
  L(gut - 0.07, yy, l$n, cex = 0.8, col = if (l$tagk == "blue") blue else grey, family = MONO, adj = c(1, 0.5), font = if (l$tagk == "blue") 2 else 1)
  for (rw in rows) { draw_row(rw, x0, yy); yy <- yy - lh }
  tx <- W - tagw + 0.04; ty <- yy + lh * length(rows)
  tcol <- switch(l$tagk, blue = blue, chip = chip, grey = "#e6e8eb")
  rrect(tx, ty - 0.085, W - 0.1, ty + 0.085, r = 0.05, col = tcol)
  L((tx + W - 0.1) / 2, ty, l$tag, cex = 0.8, col = if (l$tagk == "blue") "white" else ink, font = 2, adj = c(0.5, 0.5))
  yy <- yy - recgap
}

# ---- Band 2: the script ----------------------------------------------------------------
cols <- c(1.78, 2.98, 4.18, 5.38); colw <- 1.1           # centres of the four count columns
y2 <- bot - 0.5
arrow_down(W / 2, bot - 0.04, y2 + 0.2)
header(y2, "2", "The script:", "what it counts in this prompt, with extract.R's rules")
tt <- y2 - 0.2; tb <- tt - 1.0
L(0.12, tt - 0.32, "This prompt", cex = 0.95, font = 2)
L(0.12, tt - 0.52, format(as.POSIXct(when), "%d %b, %H:%M", tz = "Europe/London"), cex = 0.85, col = mid)
L(0.12, tt - 0.69, "UK time", cex = 0.85, col = mid)
vals <- c(1, words, length(tools), traces)
labs <- c("message", "words", "actions", if (traces == 1) "filler or pause" else "fillers and pauses")
notes <- list(c("I sent it, and it", "holds my own text"), c("in my own text", ""),
              c(sprintf("%d commands,", commands), sprintf("%d edits, %d others", edits, others)),
              c("the \u201cUm\u201d shown", "in orange"))
for (k in 1:4) {
  rrect(cols[k] - colw / 2, tb, cols[k] + colw / 2, tt, col = pale, border = NA)
  L(cols[k], tt - 0.26, vals[k], cex = 2.0, font = 2, col = blue, adj = c(0.5, 0.5))
  L(cols[k], tt - 0.52, labs[k], cex = 0.92, font = 2, adj = c(0.5, 0.5))
  L(cols[k], tt - 0.71, notes[[k]][1], cex = 0.78, col = mid, adj = c(0.5, 0.5))
  L(cols[k], tt - 0.86, notes[[k]][2], cex = 0.78, col = mid, adj = c(0.5, 0.5))
}

# ---- Band 3: the result ----------------------------------------------------------------
y3 <- tb - 0.62
for (k in 1:4) arrow_down(cols[k], tb - 0.04, y3 + 0.2)
L(0.12, tb - 0.17, sprintf("+ the other %d messages", near$messages[2] - 1), cex = 0.82, col = mid)
L(0.12, tb - 0.32, "of that day", cex = 0.82, col = mid)
header(y3, "3", "The result:", "its day's row in days.txt, the file every analysis reads")
rh <- 0.27; ttop <- y3 - 0.2
hdr <- c("date", "messages", "words", "actions", "voice_traces")
xs <- c(0.12, cols)
rect(0.02, ttop - rh, W - 0.02, ttop, col = "#eef0f3", border = NA)
for (k in 1:5) L(if (k == 1) xs[k] else xs[k], ttop - rh / 2, hdr[k], cex = 0.86, family = MONO, col = mid,
                 adj = if (k == 1) c(0, 0.5) else c(0.5, 0.5))
for (j in 1:3) {
  yr <- ttop - rh * (j + 0.5)
  if (j == 2) rect(0.02, yr - rh / 2, W - 0.02, yr + rh / 2, col = "#e3eefc", border = NA)
  v <- c(as.character(near$date[j]), near$messages[j], near$words[j], near$actions[j], near$voice_traces[j])
  for (k in 1:5) L(xs[k], yr, v[k], cex = 0.9, family = MONO, col = if (j == 2) ink else mid, font = if (j == 2) 2 else 1,
                   adj = if (k == 1) c(0, 0.5) else c(0.5, 0.5))
}
segments(0.02, ttop - rh * 4, W - 0.02, ttop - rh * 4, col = rule)
dev.off()
cat("written:", OUT, "| words", words, "| fillers and pauses", traces, "| actions", length(tools), "\n")
