# Plan 9 (plan9port) dotfiles

Personal plan9port setup for macOS and Linux, plus a way to talk to
Claude Code from inside acme. The user writes in Danish; scripts,
window labels and READMEs are in English.

## Layout

    lib/                  stowed into ~/lib (plan9port reads it from there)
      profile             rc login profile: prompt = current dir; read by `rc -l`
      plumbing            plumbing rules: editor=acme, PDFs to pdfview, include basic
      acme.layout         hand-written acme layout: `acme -l ~/lib/acme.layout`
                          (also sets the font, LiberationMono 14)
      acme.dump           the user's saved acme state: `acme -l ~/lib/acme.dump`
                          Update it with `Dump /Users/kris/src/dotfiles/plan9/lib/acme.dump`
                          in acme's top tag, then commit. Paths inside are absolute
                          (/Users/kris/…); scratch windows like /+claude are not saved.
    plan9/                mirrors $PLAN9; stowed into $PLAN9 (the plan9port checkout)
      bin/claude-say      write a reply into the acme window /+claude
      bin/claude-wait     wait for a message from /+claude; print it
      bin/claudewin.rc    shared rc functions for the chat scripts
      bin/Send            acme tag command: send the message (adds "─── claude ───")
      bin/Chat            acme tag command: add a new "─── you ───" marker
      bin/Refs            plumb every path / man reference on stdin (acme: >Refs)
      bin/pdfview         open PDF/PS in the system viewer (Preview / xdg-open)
    launchd/plan9.plumber.plist   macOS: start the plumber at login
    systemd/plumber.service       Linux: the same as a systemd user service

## Setting up a new machine

1. plan9port in ~/plan9:

       git clone https://github.com/9fans/plan9port ~/plan9
       cd ~/plan9 && ./INSTALL

2. Shell environment (the zsh dotfiles, not in this directory):

       export PLAN9=$HOME/plan9
       export PATH=$PATH:$PLAN9/bin

   $PLAN9/bin goes LAST: it contains Plan 9 versions of cat, sed, tr,
   grep, man and so on that behave differently from the system ones.

3. Stow:

       mkdir -p ~/lib
       stow -d ~/src/dotfiles/plan9 -t ~/lib lib
       stow -d ~/src/dotfiles/plan9 -t $PLAN9 plan9
       cd $PLAN9 && printf 'bin/%s\n' Chat Send Refs claude-say claude-wait claudewin.rc pdfview >> .git/info/exclude

   Re-run with `-R` after adding a file. Scripts go in plan9/bin (the
   user did not want ~/bin/rc).

4. Plumber at login. Paths in both files are hard-coded; fix them first.
   - macOS:

         ln -s ~/src/dotfiles/plan9/launchd/plan9.plumber.plist ~/Library/LaunchAgents/
         launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/plan9.plumber.plist

   - Linux:

         ln -s ~/src/dotfiles/plan9/systemd/plumber.service ~/.config/systemd/user/
         systemctl --user daemon-reload && systemctl --user enable --now plumber

     If DISPLAY differs between the service and the session, set
     NAMESPACE to the same directory in both.

5. Start acme after the plumber: `acme -l ~/lib/acme.layout`.
   acme.layout hard-codes /Users/kris paths; adjust on Linux.

## Talking to Claude through acme

The user can chat with Claude from the acme window /+claude instead of
the terminal. The window's tag has `Send` and `Chat`, and the
conversation is separated by marker lines:

    ─── you ───        the user writes below this
    ─── claude ───     Claude answers below this

The user types below the last `─── you ───` and middle-clicks Send. Send
is a real script: it appends `─── claude ───` right away, so the user
sees the message was taken, even if Claude is not listening at that
moment. A `─── claude ───` with nothing after it is a pending message.

Claude's loop:

1. Run `claude-wait` as a background Bash command (run_in_background).
   If a message is already pending, it prints it and exits at once.
   Otherwise it takes over the window's event file, passes every other
   event back to acme, and exits when the user clicks Send, printing
   the message.
2. When notified, read the task's output file: that is the user's
   message. Treat it like a message typed in the terminal.
3. Do the work. Answer with `claude-say`, either with arguments or with
   a heredoc on stdin. It writes below the pending `─── claude ───` and
   then runs Chat to add a new `─── you ───`. Also give a short summary
   in the terminal.
4. Start `claude-wait` again. Never run two at once.

If /+claude does not exist, the scripts create it. Permission prompts
still appear in the terminal, not in acme.

## Gotchas (learned the hard way)

- Set PATH explicitly in Bash commands, e.g.
  `export PLAN9=$HOME/plan9 PATH=$PLAN9/bin:/usr/bin:/bin:/opt/homebrew/bin`.
  With $PLAN9/bin first, `sed -i`, `cat -v`, `cat -s`, `tr '\n'` and
  `man` are the Plan 9 versions and fail or behave oddly. Use /usr/bin/sed,
  /bin/cat and so on when needed.
- Background processes started from Bash (plumber, acme) must have
  stdin/stdout/stderr redirected (`</dev/null >/dev/null 2>&1`), or the
  Bash call hangs until they exit.
- `B file` writes to a sam FIFO (/tmp/.sam.$USER) if it exists, and hangs
  if sam is not running. Delete a stale FIFO.
- The plumber must run before acme starts. acme only connects to the
  plumber at startup.
- acme ignores $font. Fonts come from -f/-F or acme.layout lines 2-3.
- Writing `Mx…` to a window's event file makes acme run the command
  directly. It does NOT reach the program reading events, so you cannot
  simulate a Send click. Only a real click tests claude-wait.
- plan9port's `test -d` does not follow symlinks. For $PLAN9/man/man5 use
  a real directory of symlinked files, not a symlinked directory.
- plan9port's `page` cannot render PDFs with Ghostscript 10+ (gs removed
  putdeviceprops). PDFs go to pdfview; page is still used for images.
- The launchd plumber's PATH is set in the plist and does not include
  Homebrew.
- On macOS, middle-click is Option+click and right-click is Cmd+click.

## Related

- ~/src/fileseverywhere: a 9P/Plan 9 reading guide (README.md) with papers
  in docs/. Plan 9's 9P manual section 5 is linked into plan9port with

      mkdir $PLAN9/man/man5
      ln -s ~/src/fileseverywhere/docs/plan9/sys/man/5/* $PLAN9/man/man5/

  so walk(5), read(5) and so on plumb into acme.
