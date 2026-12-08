# plan9port setup

Personal plan9port setup for macOS and Linux. It follows the Plan 9
layout of a home directory: configuration in `$home/lib`, scripts in
`$home/bin`, rc scripts in `$home/bin/rc`. plan9port itself is an
untouched checkout in `~/plan9` ($PLAN9). Nothing from here is put into it.

## Layout

    plan9/                     the stow package; `stow plan9` installs it into ~
      lib/          -> ~/lib   plan9port reads these from $home/lib
        env                    environment for plan9 tools only: EDITOR=editinacme, ~/go/bin
        profile                rc login profile (rc -l): reads env; prompt = current dir
        plumbing               plumbing rules: editor=acme, PDFs to pdfview, video to mpv,
                               include basic, git hashes to gitshow
        acme.layout            hand-written layout and font: acme -l ~/lib/acme.layout
        acme.dump              saved acme state: acme -l ~/lib/acme.dump
      bin/          -> ~/bin   scripts that are not rc (sh and so on)
        pdfview                open PDF/PS in the system viewer (Preview / xdg-open)
        rc/         -> ~/bin/rc   rc scripts
          arun                 start acme (reads ~/lib/env) with GoMono; extra args go to acme
          gitshow              show a git commit in acme (the plumbing rule for hashes)
          Tagclock             clock in the tag of the window it is run from
          cfs                  show claudefs (/claude) in acme on macOS (see below)
          Send                 acme tag command: send the message to Claude
          Chat                 acme tag command: add a new "─── you ───" marker
          claude-say           write a reply into /+claude
          claude-wait          wait for a message from /+claude; print it
          claudewin.rc         shared functions, sourced by the four above
          Refs                 plumb every path / man reference on stdin (acme: >Refs)
      launchd/plan9.plumber.plist   macOS: start the plumber at login (linked by hand)
      launchd/plan9.claudefs.plist  macOS: start claudefs at login
      systemd/plumber.service       Linux: the same as a systemd user service
      systemd/claudefs.service      Linux: claudefs as a systemd user service
      .claude/skills/plan9/         Claude Code skill: an overview of this setup (~/.claude/skills)
      CLAUDE.md, plan9-setup.md     docs; not stowed
      .stow-local-ignore            keeps the docs, launchd/ and systemd/ out of ~

The scripts in bin/rc source `claudewin.rc` from their own directory
(`` . `{dirname $0}^/claudewin.rc ``), so they must stay together.

## Setting up a machine

1. plan9port in ~/plan9:

       git clone https://github.com/9fans/plan9port ~/plan9
       cd ~/plan9 && ./INSTALL

2. Login shell environment (~/.bash_profile or ~/.zprofile; not in this
   repository):

       export PLAN9=$HOME/plan9
       export PATH=$PATH:$HOME/bin:$HOME/bin/rc:$PLAN9/bin

   $PLAN9/bin goes LAST: it contains Plan 9 versions of cat, sed, tr,
   grep, man and so on that behave differently from the system ones.
   acme and the plumber inherit this PATH, which is how a middle-click
   on Send finds ~/bin/rc/Send.

3. Stow into ~:

       cd ~/src/dotfiles
       stow --no-folding -t ~ plan9

   `--no-folding` makes ~/lib, ~/bin and ~/bin/rc real directories with
   one link per file. Without it stow may link the whole directory, and
   anything written to ~/lib (other programs' files, Dump) ends up in
   the repository. Run `stow --no-folding -R -t ~ plan9` after adding a
   file.

4. Plumber at login. The paths in both files are hard-coded (/Users/kris
   in the plist); fix them first. Both set PATH so that the plumber can
   start ~/bin/pdfview.
   - macOS:

         ln -s ~/src/dotfiles/plan9/launchd/plan9.plumber.plist ~/Library/LaunchAgents/
         launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/plan9.plumber.plist

   - Linux:

         mkdir -p ~/.config/systemd/user
         ln -s ~/src/dotfiles/plan9/systemd/plumber.service ~/.config/systemd/user/
         systemctl --user daemon-reload && systemctl --user enable --now plumber

     If DISPLAY differs between the service and the session, set
     NAMESPACE to the same directory in both.

5. Go and editinacme, so git commit and $EDITOR open in acme:

       brew install go        (Linux: the distribution's golang package)
       go install 9fans.net/go/acme/editinacme@latest

   ~/lib/env puts ~/go/bin in PATH and sets EDITOR, VISUAL and GIT_EDITOR
   to editinacme, but only for rc and acme (arun and profile read it);
   zsh is not affected. Close the window (Del) to finish the edit.

6. Start acme after the plumber with `arun`. It uses GoMono for both
   fonts (macOS: `brew install --cask font-go`) and passes any other
   arguments on to acme, e.g. `arun -l ~/lib/acme.dump`. acme.layout and
   acme.dump hard-code /Users/kris paths; adjust on Linux.

## claudefs: Claude sessions as files

claudefs (source and full docs: ~/src/fileseverywhere/claudefs) is a
9P server that serves Claude Code's sessions as /claude/index and
/claude/<id>/{title,cwd,transcript,raw}. It posts itself as `claude` in
the name space directory, next to acme and plumb.

    git clone https://github.com/caymand/fileseverywhere ~/src/fileseverywhere
    cd ~/src/fileseverywhere/claudefs && go install .
    ln -s ~/src/dotfiles/plan9/launchd/plan9.claudefs.plist ~/Library/LaunchAgents/
    launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/plan9.claudefs.plist

- It also keeps the acme chat with Claude on disk (/claude/<id>/chat,
  in, out, event); the chat window is only a view of it. See CLAUDE.md.
- macOS cannot mount 9P, so it is read with `9p read claude/...`, and in
  acme with `cfs`: right-click a /claude/... path, or a file name inside a
  /claude window, and the plumbing rules run cfs, which shows it in a
  window named after the path. `cfs` alone opens /claude/.
- Linux: mount it on /claude (9pfuse or `mount -t 9p`, see its README)
  and it is a plain directory; the cfs rules are then not used.

## acme.dump

Save the current acme state with `Dump` followed by the absolute path of
the repository file, in acme's top tag, e.g.
`Dump /Users/kris/src/dotfiles/plan9/lib/acme.dump`, then commit.
Scratch windows like /+claude are not saved.

Give the repository path, not ~/lib/acme.dump: Dump writes a temporary
file and renames it over the target, which would replace the stow link
with a plain file.

## Plan 9 manual section 5 (9P)

~/src/fileseverywhere is a 9P/Plan 9 reading guide with papers in docs/.
Link its section 5 into plan9port so walk(5), read(5) and so on plumb
into acme:

    mkdir $PLAN9/man/man5
    ln -s ~/src/fileseverywhere/docs/plan9/sys/man/5/* $PLAN9/man/man5/

It has to be a real directory of linked files: plan9port's `test -d`
does not follow symlinks.

## Notes

- plan9port's `page` cannot render PDFs with Ghostscript 10+ (gs removed
  putdeviceprops). PDFs go to pdfview; page is still used for images.
- The plumber must run before acme starts: acme connects to it only at
  startup. Update the rules of a running plumber with
  `cat $HOME/lib/plumbing | 9p write plumb/rules`.
- acme ignores $font. Fonts come from -f/-F, but with -l lines 2-3 of
  the loaded file win over -f/-F, so `arun -l file` uses the file's fonts.
- `B file` writes to a sam FIFO (/tmp/.sam.$USER) if it exists and hangs
  if sam is not running. Delete a stale FIFO.
- On macOS, middle-click is Option+click and right-click is Cmd+click.
