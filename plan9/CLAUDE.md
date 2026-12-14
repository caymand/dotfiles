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

The user can chat with Claude from an acme window instead of the
terminal. The chat is kept by claudefs, on disk, per Claude Code
session ($CLAUDE_CODE_SESSION_ID):

    /n/claude/<id>/chat     the whole chat (~/.local/state/claudefs/<id>.chat)
    /n/claude/<id>/in       Ask writes the user's message here
    /n/claude/<id>/out      claude-say writes Claude's reply here
    /n/claude/<id>/event    claude-wait reads here: it waits for an unanswered message

The window (named <dir>/+claude, tag `Ask Chat /n/claude/<id>/`) is only
a view of the chat: closing it loses nothing, and claude-wait,
claude-say or right-clicking /n/claude/<id>/chat opens it again. The
conversation is separated by marker lines:

    ─── you ───        the user writes below this
    ─── claude ───     Claude answers below this

The user types below the last `─── you ───` and middle-clicks Ask.
Ask stores the message in claudefs and appends `─── claude ───`, so
the message waits there even if Claude is not listening.

Claude's loop:

1. Run `claude-wait` as a background Bash command (run_in_background).
   It reads /n/claude/<id>/event: if a message is unanswered it prints it
   at once, otherwise it waits until the user clicks Ask.
2. When notified, read the task's output file: that is the user's
   message. Treat it like a message typed in the terminal. Empty output
   means claudefs or the read was stopped; check, then wait again.
3. Do the work. Answer with `claude-say`, with arguments or a heredoc on
   stdin, run from the directory commands in the window should run in.
   It stores the reply and shows it below the pending `─── claude ───`,
   then adds a new `─── you ───`. Also give a short summary in the
   terminal.
4. Start `claude-wait` again. Never run two at once.

claudefs must be running (launchd plan9.claudefs). Permission prompts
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
  itself; the program reading events never sees it. Test the chat
  without clicks through claudefs: `echo hi | 9p write claude/<id>/in`.
- acme's built-in commands (Cut Del Delete Dump Edit Exit Font Get ID
  Incl Indent Kill Load Local Look New Newcol Paste Put Putall Redo Send
  Snarf Sort Tab Undo Zerox) win over a script of the same name: the chat
  command is Ask, not Send, because acme's Send just pastes the snarf.
- More pitfalls (plumber before acme, fonts, sam FIFO, Ghostscript):
  plan9-setup.md, "Notes".

## claudefs

Claude Code's sessions are served as files by claudefs, a 9P server in
Go: ~/src/fileseverywhere/claudefs (its README has the design). It
posts `claude` in the name space directory:

    9p read claude/index                 one line per session
    9p read claude/<id>/transcript       a conversation as text

Its own clients speak 9P to it (see plan9-setup.md, "File servers:
programs speak 9P"). It also mounts itself on /n/claude
(`claudefs -m /n/claude`, through 9pfuse), so acme, ls and grep open it
like any directory (macOS: needs macFUSE).
After changing the code:
`go install .` in that directory, then
`launchctl kickstart -k gui/$(id -u)/plan9.claudefs`. Test a copy with
`claudefs -s claudetest` so the running one is not disturbed.

