# plan9 (plan9port dotfiles)

The user's plan9port setup, and a way to talk to Claude Code from inside
acme. The user writes in Danish; scripts, window labels and docs are in
English.

How it is laid out and installed: **plan9-setup.md**. Read it before
moving files or changing how things are installed. A short overview for
any Claude session, wherever it runs, is the `plan9` skill
(.claude/skills/plan9/SKILL.md here, stowed to ~/.claude/skills): keep
it in step when the setup changes.

## Where things go

- rc scripts: `bin/rc/` (installed as ~/bin/rc). Start them with
  `#!/usr/bin/env rc`.
- Other scripts: `bin/` (~/bin).
- Environment for plan9 tools only (EDITOR=editinacme, ~/go/bin):
  `lib/env`, read by arun and profile. Not zsh.
- plan9port configuration (profile, plumbing, acme layouts): `lib/` (~/lib).
- Never put files into $PLAN9 (~/plan9): it is an unchanged plan9port
  checkout.
- After adding a file: `cd ~/src/dotfiles && stow --no-folding -R -t ~ plan9`.
- A new top-level file or directory that must not land in ~ goes into
  `.stow-local-ignore`.

## Talking to Claude through acme

A Claude session can run in an acme window instead of a terminal.
claudefs runs it (`claude -p` with stream-json, in the session's
directory) and serves it as /n/claude/<id>/; `Claudewin` (bin/rc) is
the window onto it, an rc script in the manner of adict:

    Claudewin            a new session in the current directory
                         (middle-click it in a directory's tag)
    Claudewin <id>       resume a session; right-click an id anywhere,
                         e.g. in /n/claude/index (the plumbing rule)

The window, <dir>/+claude, shows /n/claude/<id>/out: the transcript so
far, then the conversation as it goes, between marker lines:

    ─── you ───        the user writes below this
    ─── claude ───     Claude answers below this

The last you marker is the window's own prompt: out is inserted above
it (acme address `$-/^─── you ───$/-#1`, written to data), so the user
can write below it while Claude works. The output loop and Send take
turns at the window's addr with a lock directory, since acme's addr
belongs to the window, not to the open file.

Tag commands: Send (the text after the last you marker goes to in; sent
while Claude works, claudefs queues it for the end of the turn),
Allow / Deny (the waiting permission question; "Deny reason" passes a
reason to Claude), Stop (interrupt), Jobs (<dir>/+jobs shows
/n/claude/<id>/jobs; it also opens and refreshes itself when out says
a job started or ended), Done (marks the window clean, so
Exit does not call it modified; it clears undo). Closing the window ends the
session: Claudewin holds clone open, as a /net conversation lives while
its ctl is open. Claudewin reads the window's event file, so acme
passes it Send too (as with win); in a window no program reads, acme's
built-in Send would win.

A session can open more acme windows, for a drawing, a listing or a
long answer: `... | plumb -i -d edit -a 'action=showdata filename=<dir>/+<name>'`
(claudefs tells the sessions it runs, with --append-system-prompt).

Test without clicks through claudefs: hold a session open with
`{echo new $dir; sleep 600} | 9p rdwr claude/clone`, then
`echo hi | 9p write claude/<id>/in`, `9p read claude/<id>/ctl`
(idle, busy, asking). out never ends while the session lives: read it
with a timeout.

## Running plan9port from Bash

- Set PATH explicitly, with the system tools first:

      export PLAN9=$HOME/plan9 PATH=/usr/bin:/bin:/opt/homebrew/bin:$HOME/bin:$HOME/bin/rc:$HOME/plan9/bin

  With $PLAN9/bin first, `sed -i`, `cat -v`, `cat -s`, `tr '\n'` and
  `man` are the Plan 9 versions and fail or behave oddly.
- Background processes (plumber, acme) need stdin/stdout/stderr
  redirected (`</dev/null >/dev/null 2>&1`), or the Bash call hangs
  until they exit.
- Writing `Mx…` to a window's event file makes acme run the command
  itself; the program reading events never sees it. Real clicks cannot
  be simulated: test a client's commands by running what its event
  handler runs.
- acme's built-in commands (Cut Del Delete Dump Edit Exit Font Get ID
  Incl Indent Kill Load Local Look New Newcol Paste Put Putall Redo Send
  Snarf Sort Tab Undo Zerox) win over a script of the same name, except
  in a window whose event file a program reads: then the program gets
  them first (win's and Claudewin's Send).
- Never mount acme itself (acme -m): acme stats a mount point when it
  lists the directory holding it, so it deadlocks on its own 9pfuse.
- More pitfalls (plumber restarts, fonts, sam FIFO, Ghostscript):
  plan9-setup.md, "Notes".

## claudefs

claudefs, a 9P server in Go (~/src/fileseverywhere/claudefs; its
README has the design), posts `claude` in the name space directory and
mounts itself on /n/claude (9pfuse):

    /n/claude/index        every session on disk, newest first; * = live
    /n/claude/clone        write "resume <id>" or "new <dir>", read the id
    /n/claude/<id>/        live sessions only: ctl in out perm jobs cwd title transcript

Old sessions are only lines in index; a directory exists while someone
holds the session open. After changing the code: `go install .` in
that directory, then `systemctl --user restart claudefs` (macOS:
`launchctl kickstart -k gui/$(id -u)/plan9.claudefs`); that ends the
live sessions. Test a copy with `claudefs -s claudetest` so the running
one is not disturbed. The sessions run in the user's permission mode
(auto): a test message can really do what it asks.
