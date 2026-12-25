---
name: cron
description: "every action of the cron tool: schedules, checks, limits, how a fire's answer arrives, and wakes nobody types"
---

A job runs only while a nodecode process does. One that a shell started ends with the
last shell, so for jobs that are to run unattended tell the operator to have a service:
`nodecode-odin gateway on` on Linux with systemd, else `nodecode-odin serve` kept
running. A fire that came due meanwhile still goes out when nodecode is back within half
the time to the next one, two minutes at least and two hours at most. Later it is
recorded as missed, and many missed ones are one.

## Schedules

| written | is |
|---|---|
| `30m`, `every 2h`, `every hour`, `1h 30m` | an interval, a minute at least |
| `in 45m` | once, that far from now |
| `at 17:30`, `at 9am` | once, the next such time |
| `2026-09-10T09:00`, `2026-09-10 09:00`, with `Z` or `+02:00` | once, then |
| `every day at 9am`, `weekdays at 9:30`, `weekends at noon`, `every monday 9am`, `every mon,wed at 18:00` | the wall clock |
| `0 9 * * 1-5`, `*/15 * * * *` | five-field cron: lists, ranges, steps, names of months and weekdays. With both fields of days given, either is enough |

Clock times are local, or of the setting `timezone`. A time the clock skips as it goes
ahead comes when it lands; one it shows twice comes the first time.

## Actions

| action | takes |
|---|---|
| `add` | `schedule`, `prompt`; `name`, `folder`, `check`, `minutes`, `provider` with `model` |
| `list`, `show`, `runs` | `id` for the last two; `runs` is the last outcomes |
| `edit` | `id` and what changes: `schedule`, `prompt`, `name`, `folder`, `check`, `minutes` |
| `pause`, `resume`, `remove` | `id`; the job's session stays after `remove` |
| `run` | `id`: fires now, beside the schedule and without the check; `note` is told to it |

## What a fire is

A turn in the job's own session, which keeps what the earlier ones said. Its whole
answer is sent to the session that made the job, as its next prompt, or behind the turn
that runs there. A fire that answers exactly SILENT, or nothing, sends nothing: ask for
that in the prompt when most fires will find nothing. Past the time limit (the setting
`timeout_minutes`, 10, or the job's `minutes`) its calls are refused, so that it answers
with what it has. While one fire runs, the next is skipped.

After three failures in a row (`pause_after_failures`) a job pauses itself, and the session
that made it is told once, with the last failure. `resume` starts it again. A job's own
session cannot add, edit, resume, run or remove jobs.

## Checks

For a job that waits on something, a build, a file, a reply, give `check` a shell command.
It runs before each scheduled fire in the job's folder and costs nothing. Exit 0 fires,
with what it printed. Exit 1 lets the moment pass without a turn. Any other exit, or more
than `check_timeout_seconds` (60), is a failure. `grep -q`, `test` and `[ ]` answer 0 or 1
already: `grep -q 'build done' run.log`.

## Wakes

A wake is one job, `wake`, that keeps its own clock and that nobody prompts. Only the
operator turns it on: `/wake on min=15m max=4h calls=40 tokens=200000`, with `minutes=`,
`provider=` and `model=` if need be; `/wake off`, `/wake now`, and `/wake` for how it
stands. Its answers go to the session where it was turned on.

Before each wake it is looked up, at no cost, whether anything is new: jobs that went
wrong, turns that ended in other sessions, promises in their answers to come back to
something, files changed in `wake_folders`. With nothing new it is passed over, and the gap
doubles up to `max`. With `tokens`, a wake is passed over while those of the last 24 hours have
used that many.

A wake may only look. Of `eval` it may use what reads, computes and prints: `nc.read_file`,
`nc.recall`, `nc.sessions`, `nc.help` and the like, `nc.sh` with one line of programs that read
(`ls`, `cat`, `grep`, `git log`, `gh pr list`), and core packages that only compute. The rest
is refused, and `define` too. It ends with SILENT when nothing is worth a line, and may say when
to wake next with `next_wake`: `schedule` "2h" and why in `note`, held to the bounds.
