// service keeps a home's organism running through the operating system.
package service

// How long the organism may go without a sign of life before systemd ends it.
WATCHDOG :: 60
// And while it builds its cells, before it can give one.
STARTING :: 300

HELP :: `usage: nodecode-odin gateway [VERB]

The gateway is this home's organism kept running by the operating system: with
no shell open, from each login on, and again after a crash.

  status             where it stands
  on                 run it from now on
  off [--force]      stop it, and run it no more
  restart [--force]  run this build of it, with the settings as they are now
  logs [--follow]    its last 60 lines
  setup NAME         join a chat: telegram, discord or slack. It says what to do
                     there, and takes the secrets without showing them; from a
                     pipe it reads them a line each
--force is for a stop from inside it, which ends what asked for it too.
`
