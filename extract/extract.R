# extract.R: builds the dataset portfolio/days.txt
#
# What it makes: one row per day, from 24 September to 26 November 2026, with
# five columns:
#   date      the day, UK time
#   messages  messages I sent to Claude Code that day, in the desktop app or in Cursor
#   words     words I typed or spoke in those messages, without attached notes,
#             pasted text or code
#   actions   actions Claude took in reply: running a command, reading or editing
#             a file, searching the web
#   voice_traces  fillers (um, uh, erm) and mid-sentence pauses ("word... word") in my words
#
# Where the days come from: Claude Code deletes a Cursor session's log 30 days
# after the session last changed. Each day is therefore read from the earliest
# copy of the logs that still held it whole:
#   24 Sep to 21 Oct   extract/messages_2026-10-23.txt, the messages my first
#                      extractor listed from the logs on 23 October
#   22 Oct to 10 Nov   the copy of the logs I froze on 11 November
#   11 Nov to 26 Nov   the copy of the logs I froze on 27 November
# The sessions in which I built this portfolio are not counted.
#
# Run it from the project folder: open "R Assignment.Rproj", then Source this file.

library(jsonlite)

# 1. Settings -----------------------------------------------------------------

START   <- as.Date("2026-09-24")
END     <- as.Date("2026-11-26")
OCTOBER <- "extract/messages_2026-10-23.txt"
COPY1   <- "C:/Users/Ghulam/matpmda-raw-logs/2026-11-11/claude-projects"   # used for 22 Oct to 10 Nov
COPY2   <- "C:/Users/Ghulam/matpmda-raw-logs/2026-11-27/claude-projects"   # used for 11 Nov to 26 Nov
OUT     <- "portfolio/days.txt"
SKIP    <- "c--users-ghulam-claudecodeprojects-r-assignment"               # this portfolio's own sessions

# 2. Text rules ---------------------------------------------------------------

ATTACHED <- "(?s)<(ide_opened_file|ide_selection|system-reminder|artifact-view-context)[^>]*>.*?</\\1>"
PASTED   <- "(?s)<pasted_content[^>]*>.*?</pasted_content[^>]*>"
REPLY    <- "<!-- reply[^>]*-->"                       # marks a reply to a quoted line
QUOTED   <- "(?m)^>.*$"                                # the quoted line itself
COMMENT  <- "(?s)=== BEGIN ARTIFACT COMMENT (\\S+) ===\\n(.*?)\\n=== END ARTIFACT COMMENT \\1 ==="
FENCED   <- "(?s)```.*?```"
AUTO     <- c("This session is being continued", "Base directory for this skill", "[Request interrupted")
FILLER   <- "(*UCP)(?i)\\b(um+|uh+|erm)\\b"
PAUSE    <- "(*UCP)[A-Za-z]\\.\\.\\.\\s*[A-Za-z]"

strip     <- function(x) gsub("(*UCP)^\\s+|\\s+$", "", x, perl = TRUE)
n_matches <- function(pattern, x) lengths(regmatches(x, gregexpr(pattern, x, perl = TRUE)))
n_words   <- function(x) {
  x <- strip(x)
  if (x == "") 0L else length(strsplit(x, "(*UCP)\\s+", perl = TRUE)[[1]])
}
block_types <- function(content) {
  if (!is.list(content)) return(character(0))
  vapply(content, function(b) if (is.list(b) && !is.null(b[["type"]])) b[["type"]] else "", "")
}
# my own words in a message: a comment sent from an artifact page is the quoted
# comment inside the app's header; a reply to a quoted line is the reply, not the quote
own_words <- function(t) {
  if (startsWith(t, "[Artifact comment sent to Claude]")) {
    m <- regmatches(t, regexec(COMMENT, t, perl = TRUE))[[1]]
    t <- if (length(m) == 3) gsub("(?m)^> ?", "", m[3], perl = TRUE) else ""
  }
  if (grepl("<!-- reply", t, fixed = TRUE)) {
    t <- gsub(QUOTED, " ", gsub(REPLY, " ", t, perl = TRUE), perl = TRUE)
  }
  strip(t)
}
text_of <- function(content) {
  if (is.null(content)) return("")
  if (!is.list(content)) return(content)
  txt <- vapply(content, function(b) {
    if (is.list(b) && identical(b[["type"]], "text")) {
      if (is.null(b[["text"]])) "" else b[["text"]]
    } else NA_character_
  }, "")
  paste(txt[!is.na(txt)], collapse = "\n")
}

# 3. Read one copy of the logs: every message I sent, with its words, actions and traces

read_copy <- function(logs) {
  folders <- list.dirs(logs, recursive = FALSE)
  names_l <- tolower(basename(folders))
  folders <- folders[names_l != SKIP & !grepl("appdata-local-temp", names_l, fixed = TRUE)]
  files   <- unlist(lapply(folders, list.files, pattern = "\\.jsonl$", full.names = TRUE))

  first_time <- function(f) {                      # when the session began
    lines <- readLines(f, n = 200, encoding = "UTF-8", warn = FALSE)
    i <- grep("\"timestamp\"", lines, fixed = TRUE)[1]
    if (is.na(i)) return(NA_character_)
    ts <- fromJSON(lines[i], simplifyVector = FALSE)[["timestamp"]]
    if (is.null(ts)) NA_character_ else ts
  }
  first <- vapply(files, first_time, "", USE.NAMES = FALSE)
  files <- files[!is.na(first)][order(first[!is.na(first)], files[!is.na(first)])]

  seen   <- new.env(hash = TRUE)   # record ids already read: resumed sessions copy old records
  utc    <- character(0)           # one entry per message, in the order found
  words  <- integer(0)
  traces <- integer(0)
  calls  <- integer(0)

  for (f in files) {
    current <- 0                    # the message that Claude's actions belong to; 0 = none
    lines   <- readLines(f, encoding = "UTF-8", warn = FALSE)
    lines   <- lines[grepl("\"type\":\"(user|assistant)\"", lines, perl = TRUE)]
    for (line in lines) {
      r <- fromJSON(line, simplifyVector = FALSE)
      if (isTRUE(r[["isSidechain"]])) next          # a helper agent's own thread
      id <- if (is.null(r[["uuid"]])) "<none>" else r[["uuid"]]
      if (exists(id, envir = seen, inherits = FALSE)) next
      assign(id, TRUE, envir = seen)
      type    <- if (is.null(r[["type"]])) "" else r[["type"]]
      content <- r[["message"]][["content"]]

      if (type == "user" && !isTRUE(r[["isMeta"]])) {
        if ("tool_result" %in% block_types(content)) next       # the result of an action, not a message
        t   <- own_words(strip(gsub(ATTACHED, " ", text_of(content), perl = TRUE)))
        own <- strip(gsub(PASTED, " ", t, perl = TRUE))
        if (t == "" || startsWith(own, "<") || any(startsWith(own, AUTO))) next   # added by the app itself
        typed   <- gsub(FENCED, " ", own, perl = TRUE)
        utc     <- c(utc, r[["timestamp"]])
        words   <- c(words, n_words(typed))
        traces  <- c(traces, n_matches(PAUSE, typed) + n_matches(FILLER, typed))
        calls   <- c(calls, 0L)
        current <- length(utc)
      } else if (type == "assistant" && current > 0) {
        calls[current] <- calls[current] + sum(block_types(content) == "tool_use")
      }
    }
  }
  when <- as.POSIXct(sub("Z$", "", utc), format = "%Y-%m-%dT%H:%M:%OS", tz = "UTC")
  data.frame(datetime = format(when, "%Y-%m-%d %H:%M:%S", tz = "Europe/London"),
             words = words, actions = calls, traces = traces)
}

# 4. Total the messages by day ---------------------------------------------------

by_day <- function(m, from, to) {
  days <- as.character(seq(from, to, by = "day"))
  day  <- factor(substr(m$datetime, 1, 10), levels = days)
  keep <- !is.na(day)
  data.frame(date     = days,
             messages = as.vector(table(day[keep])),
             words    = as.vector(tapply(m$words[keep],   day[keep], sum, default = 0)),
             actions  = as.vector(tapply(m$actions[keep], day[keep], sum, default = 0)),
             voice_traces = as.vector(tapply(m$traces[keep], day[keep], sum, default = 0)))
}

october <- read.table(OCTOBER, header = TRUE, sep = "\t", stringsAsFactors = FALSE)
copy1   <- read_copy(COPY1)
copy2   <- read_copy(COPY2)

d <- rbind(by_day(october, START, as.Date("2026-10-21")),
           by_day(copy1, as.Date("2026-10-22"), as.Date("2026-11-10")),
           by_day(copy2, as.Date("2026-11-11"), END))

# 5. Check: the 23 October list and the 11 November copy agree on the days they share

a <- by_day(october, as.Date("2026-10-12"), as.Date("2026-10-21"))
b <- by_day(copy1,   as.Date("2026-10-12"), as.Date("2026-10-21"))
print(cbind(a, copy_11_nov = b[, -1]))

# 6. Write the dataset -------------------------------------------------------------

write.table(d, OUT, sep = "\t", quote = FALSE, row.names = FALSE, eol = "\n")
cat("days:", nrow(d), "| days with messages:", sum(d$messages > 0), "| messages:", sum(d$messages), "\n")
