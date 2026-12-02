# How the dataset was made:

`portfolio/days.txt` is built by `extract/extract.R` from my own Claude Code logs. Nothing in it is typed by hand or edited afterwards: running the script again on the same sources gives the same file.

## The source:

Claude Code keeps a log of every session on this computer, whether I work in the Claude desktop app or in the Claude Code extension inside the Cursor editor: one file per session, one record per line, each record written as JSON.

Claude Code deletes the log of a Cursor session 30 days after the session last changed (the desktop app's logs are kept). A day can therefore only be counted whole from a copy of the logs made within 30 days of it. There are three such copies:

| Days | Source |
|---|---|
| 24 September to 21 October | `extract/messages_2026-10-23.txt`: the messages my first extractor listed from the logs on 23 October, one row per message with its time, words, actions and traces |
| 22 October to 10 November | The copy of the logs I froze on 11 November, in `C:\Users\Ghulam\matpmda-raw-logs\2026-11-11\` |
| 11 November to 26 November | The copy of the logs I froze on 27 November, in `C:\Users\Ghulam\matpmda-raw-logs\2026-11-27\` |

Each day is read from the earliest copy that holds it whole. Since 11 November Claude Code has been set to keep all logs, so nothing was deleted between the second and third copies.

## The window:

Term began on 21 September. The 23 October copy holds every day whole from 24 September: in it, no Cursor session that ended before 24 September survives, while short Cursor sessions are common after that date. So the window starts on 24 September and ends on 26 November, the last full day before the third copy. The sessions of this portfolio's own project are not counted, and neither is a temporary test folder.

## How the script decides what is a message:

A record counts as a message only if all of these hold:

1. **It is something I sent:** A user record, not marked as an automatic message, and not part of a helper agent's own thread.
2. **It is not the result of an action:** Records that carry an action's output back to the session are skipped.
3. **It has my own text:** Besides any notes the app attaches by itself (open files, selected lines, system reminders, the artifact page I was viewing), the record holds text I wrote, and that text does not start with a tag or with a message the app writes itself ("This session is being continued", "[Request interrupted", "Base directory for this skill").
4. **It is not a copy:** Resumed sessions repeat earlier records, so each record id is used once.

## The columns:

| Column | How it is computed |
|---|---|
| `date` | The UK date of each message (the clocks changed on 25 October) |
| `messages` | The number of messages that day |
| `words` | Words in my own text, added over the day's messages; notes the app attaches, pasted text and code blocks are not counted. For a reply to a quoted line, the reply is counted and the quote is not; for a comment sent from an artifact page, the comment is counted and the app's header around it is not |
| `actions` | Actions taken in reply (running a command, reading or editing a file, searching the web) between each message and my next one, added over the day; starting a helper agent counts as one |
| `voice_traces` | Fillers (um, uh, erm, as whole words) and mid-sentence pauses (a letter, three dots, a letter) in my own text, added over the day |

A day without messages has 0 in every column.

## The result:

64 days; I used Claude on 58 of them, with 1,705 messages in all. The file is tab-separated with one header line.

## Checks:

- **The sources agree where they overlap:** The script prints the daily totals of the 23 October list and of the 11 November copy for 12 to 21 October, the days both hold. Words, actions and traces match on every day, and messages on every day but 21 October. There the 11 November copy has one more message: one with none of my own words, sent while viewing an artifact page, which the first extractor did not recognise as a message; its actions are counted on that day in both sources.
- **The rules were checked on the desktop record:** Applied to the desktop app's messages from 26 March to 10 November, the rules were compared row by row with an independent implementation and every value matched. Every record they leave out was sorted by reason and its opening checked, and the actions of 300 random messages were recounted by a second method, by time between my messages instead of record order: all 300 match.

## To rebuild it:

Open `R Assignment.Rproj` in RStudio and run `source("extract/extract.R")`. It takes about four minutes and needs the `jsonlite` package.

Figure 1 of the report, which follows one real prompt through these steps, is drawn by `source("extract/process.R")` into `portfolio/process.png`. It counts the prompt with this script's own rules, so its numbers always agree with the dataset.
