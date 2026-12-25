---
name: team-work
description: How to open a team of sessions on a hard task, write its scorer, and read what it made
---
A team is `cells.team.nodes` identical sessions, all with the same prompt. Nobody has a
role, and they send each other no messages: the files of their folder are the only way.
It costs as much as that many sessions, so use it where tries differ and can be compared.

1. Write the task so that it stands alone. Name files by their whole path. The sessions
   work in copies inside their own `work-K/` and change nothing outside the folder.
2. If a result can be measured, write a scorer: an executable file that is called as
   `./score CANDIDATE` with the path of a candidate relative to the team's folder. Its
   last line is one number, higher is better. It exits with 0 only when the task is met.
   It is copied alone, so it must find what else it needs by a whole path. Try it on a
   poor candidate first: it must print a number and exit with 1.
3. Call the tool `team` with action open, and end your turn. The end comes as a prompt:
   when a session wrote SOLVED, when all of them have come to rest, or when the time is
   over. The best score named there was run through the scorer once more.
4. Read the result in the folder, and carry over yourself what the operator wants kept.

What is in the folder:

    TASK.md           the task
    team.json         the sessions, what each has spent, and the budget
    LOG               what they found, a line each, written with ./log K KIND "TEXT"
    DISCONFIRMED      what failed, and the command that showed it
    ADOPTED           who took over what from whom, and why
    work-K/           what session K works on
    best/ best.lock   the one result of the team, replaced only under flock

And in one with a scorer:

    score verify      the scorer, and ./verify K CANDIDATE, which runs it and notes the score
    SCORES            what verify noted
    slots/slot-K/     who has which K, and its approach
    SOLVED            written by the session whose verify met the task

A session that is at rest with budget left is prompted again three times, only in a team
with a scorer. Without one there is no best score: the product is LOG, best/ and work-K/,
and action best shows the last findings and the size of what is there.

The operator has a standing team in each session, with `/team TASK`. Its folder is named
by `/team`, and you may read it.
