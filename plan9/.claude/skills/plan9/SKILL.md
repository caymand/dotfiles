---
name: plan9
description: The user's plan9port setup (acme, plumber, rc) on macOS and Linux, their own 9P file servers in ~/src/fileseverywhere (claudefs, which serves Claude Code sessions and the acme chat as /n/claude, and a planned worktree server), and the acme chat window through which the user talks to Claude. Use when working in acme or plan9port, when a message arrives through claude-wait, when changing ~/src/dotfiles/plan9, plumbing rules or rc scripts, or when building or using these 9P servers.
---

# The plan9 setup

plan9port is an unchanged checkout in ~/plan9 ($PLAN9). Everything of
the user's own lives in ~/src/dotfiles/plan9 and is stowed into ~ with
`cd ~/src/dotfiles && stow --no-folding -R -t ~ plan9`:

    lib/      -> ~/lib       profile, env, plumbing, acme.layout, acme.dump
    bin/      -> ~/bin       sh scripts (pdfview)
    bin/rc/   -> ~/bin/rc    rc scripts: Ask Chat claude-say claude-wait
                             claudewin.rc Refs arun gitshow Tagclock

Never put files into $PLAN9. The user writes Danish; code, scripts,
window labels and docs are in English. Read before changing things:

- ~/src/dotfiles/plan9/CLAUDE.md         rules and the chat loop in detail
- ~/src/dotfiles/plan9/plan9-setup.md    layout, installing, pitfalls
- ~/src/fileseverywhere/README.md        the user's 9P / Plan 9 reading guide
- ~/src/fileseverywhere/claudefs/README.md  claudefs: design, name space, next steps

## Running plan9port from Bash

Set PATH with the system tools first, or sed/cat/tr/grep are the Plan 9
versions and behave differently:

    export PLAN9=$HOME/plan9 PATH=/usr/bin:/bin:/opt/homebrew/bin:$HOME/bin:$HOME/bin/rc:$HOME/plan9/bin

Background programs need `</dev/null >/dev/null 2>&1` or the call hangs.
macOS file names are case-insensitive: a script must not share a name
with anything in $PLAN9/bin in any case (Clock ran plan9port's clock).

## Talking through acme

The user may write in an acme chat window (<dir>/+claude, its tag
`Ask Chat /n/claude/<id>/`). The chat itself lives in claudefs, saved on
disk per session (<id> = $CLAUDE_CODE_SESSION_ID); the window is a
view and may be closed. The loop:

1. Run `claude-wait` with run_in_background. It reads
   /n/claude/<id>/event and prints the user's message when they click
   Ask, or at once if one is unanswered.
2. On the notification, read the task's output file: that is the message.
3. Do the work. Answer with `claude-say` (heredoc on stdin), run from
   the directory commands in the window should run in. Also give a
   short summary in the terminal.
4. Start `claude-wait` again. Never two at once.

## 9P and acme from scripts

    9p ls acme; 9p read acme/index           windows: id … name
    9p read acme/<id>/body|tag               contents
    echo -n addr=dot | 9p write acme/<id>/ctl; 9p read acme/<id>/xdata   the selection
    echo 'name /x/+y' | 9p write acme/<id>/ctl                          ctl lines need \n for name
    cat ~/lib/plumbing | 9p write plumb/rules                           reload plumbing
    plumb -d '' -w DIR -a click=N 'text'                                 test a rule as a right-click

$PLAN9/lib/acme.rc gives rc helpers: newwindow, winname, winctl,
winwrite, wineventloop. Writing `Mx…` to an event file makes acme run
the command itself; real clicks cannot be simulated.

acme's built-in commands (Cut Del Delete Dump Edit Exit Font Get ID
  Incl Indent Kill Load Local Look New Newcol Paste Put Putall Redo Send
  Snarf Sort Tab Undo Zerox) win over a script of the same name: the chat
  command is Ask, not Send, because acme's Send just pastes the snarf.

Plumbing rules are tried in order; rules after `include basic` only see
what basic did not take. Rules that `plumb start` a command run it in
the plumber's directory, not $wdir: pass $wdir as an argument.

## The user's 9P file servers (~/src/fileseverywhere)

Written in Go, in Plan 9 terms: each is a file server that speaks 9P,
posted as a Unix socket in the name space directory (`namespace`,
/tmp/ns.$USER.:0) next to acme and plumb. Clients speak 9P to them,
on macOS and Linux alike (`9p ls/read/write <name>/...`, acme scripts,
Go clients). For acme and Unix programs a server mounts itself with
`-m mtpt` (9pfuse, as plan9port's fontsrv -m and acme -m do); Linux
only. Remote ones join the same name space with srv(4) or import(4).
Use the
papers' words: file server, name space, mount, bind, ctl/clone/event
files.

claudefs (posted as `claude`, reached as /n/claude) serves Claude Code's
sessions from ~/.claude/projects and the acme chats:

    /n/claude/index                         one line per session
    /n/claude/<id>/title cwd transcript raw  read only
    /n/claude/<id>/chat in out event        the acme chat (see above)

Started by launchd (plan9.claudefs) or systemd. After changing it:
`go install .` in ~/src/fileseverywhere/claudefs, then
`launchctl kickstart -k gui/$(id -u)/plan9.claudefs`. Test a copy with
`claudefs -s claudetest -c /tmp/x` so the running one is untouched. It
runs as `claudefs -m /n/claude`, a mounted directory that acme, ls and
grep open directly (macOS: needs macFUSE).

Planned: a worktree file server for git repositories, after 9front's
git/fs: /git/<repo>/worktree/<name>/{path,branch,head,status,diff,log,ctl},
and /n/claude/<id>/worktree linking a session to the worktree it worked
in. See claudefs/README.md, "Next".

plan9port's `9p` crashes (exit 139) on any error reply; that is the
client, not the server.
