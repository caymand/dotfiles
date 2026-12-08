# plan9 (plan9port dotfiles)

The user's plan9port setup, and a way to talk to Claude Code from inside
acme. The user writes in Danish; scripts, window labels and docs are in
English.

How it is laid out and installed: **plan9-setup.md**. Read it before
moving files or changing how things are installed.

## Where things go

- rc scripts: `bin/rc/` (installed as ~/bin/rc). Start them with
  `#!/usr/bin/env rc`.
- Other scripts: `bin/` (~/bin).
- plan9port configuration (profile, plumbing, acme layouts): `lib/` (~/lib).
- Never put files into $PLAN9 (~/plan9): it is an unchanged plan9port
  checkout.
- After adding a file: `cd ~/src/dotfiles && stow --no-folding -R -t ~ plan9`.
- A new top-level file or directory that must not land in ~ goes into
  `.stow-local-ignore`.

## Talking to Claude through acme

The user can chat with Claude from the acme window /+claude instead of
the terminal. The window's tag has `Send` and `Chat`, and the
conversation is separated by marker lines:

    ─── you ───        the user writes below this
    ─── claude ───     Claude answers below this

The user types below the last `─── you ───` and middle-clicks Send. Send
appends `─── claude ───` at once, so the message is kept even if Claude
is not listening. A `─── claude ───` with nothing after it is a pending
message.

Claude's loop:

1. Run `claude-wait` as a background Bash command (run_in_background).
   If a message is already pending, it prints it and exits at once.
   Otherwise it takes over the window's event file, passes every other
   event back to acme, and exits when the user clicks Send, printing
   the message.
2. When notified, read the task's output file: that is the user's
   message. Treat it like a message typed in the terminal.
3. Do the work. Answer with `claude-say`, with arguments or a heredoc on
   stdin. It writes below the pending `─── claude ───` and then runs
   Chat to add a new `─── you ───`. Also give a short summary in the
   terminal.
4. Start `claude-wait` again. Never run two at once.

If /+claude does not exist, the scripts create it. Permission prompts
still appear in the terminal, not in acme.

## Running plan9port from Bash

- Set PATH explicitly, with the system tools first:

      export PLAN9=$HOME/plan9 PATH=/usr/bin:/bin:/opt/homebrew/bin:$HOME/bin:$HOME/bin/rc:$HOME/plan9/bin

  With $PLAN9/bin first, `sed -i`, `cat -v`, `cat -s`, `tr '\n'` and
  `man` are the Plan 9 versions and fail or behave oddly.
- Background processes (plumber, acme) need stdin/stdout/stderr
  redirected (`</dev/null >/dev/null 2>&1`), or the Bash call hangs
  until they exit.
- Writing `Mx…` to a window's event file makes acme run the command
  itself; the program reading events never sees it. A Send click cannot
  be simulated: only a real click tests claude-wait.
- More pitfalls (plumber before acme, fonts, sam FIFO, Ghostscript):
  plan9-setup.md, "Notes".
