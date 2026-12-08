# plan9port setup

Personal plan9port setup for macOS and Linux. It follows the Plan 9
layout of a home directory: configuration in `$home/lib`, scripts in
`$home/bin`, rc scripts in `$home/bin/rc`. plan9port itself is an
untouched checkout in `~/plan9` ($PLAN9). Nothing from here is put into it.

## Layout

    plan9/                     the stow package; `stow plan9` installs it into ~
      lib/          -> ~/lib   plan9port reads these from $home/lib
        profile                rc login profile (rc -l): prompt = current dir
        plumbing               plumbing rules: editor=acme, PDFs to pdfview, include basic
        acme.layout            hand-written layout and font: acme -l ~/lib/acme.layout
        acme.dump              saved acme state: acme -l ~/lib/acme.dump
      bin/          -> ~/bin   scripts that are not rc (sh and so on)
        pdfview                open PDF/PS in the system viewer (Preview / xdg-open)
        rc/         -> ~/bin/rc   rc scripts
          arun                 start acme with GoMono as both fonts; extra args go to acme
          Send                 acme tag command: send the message to Claude
          Chat                 acme tag command: add a new "─── you ───" marker
          claude-say           write a reply into /+claude
          claude-wait          wait for a message from /+claude; print it
          claudewin.rc         shared functions, sourced by the four above
          Refs                 plumb every path / man reference on stdin (acme: >Refs)
      launchd/plan9.plumber.plist   macOS: start the plumber at login (linked by hand)
      systemd/plumber.service       Linux: the same as a systemd user service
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

5. Start acme after the plumber with `arun`. It uses GoMono for both
   fonts (macOS: `brew install --cask font-go`) and passes any other
   arguments on to acme, e.g. `arun -l ~/lib/acme.dump`. acme.layout and
   acme.dump hard-code /Users/kris paths; adjust on Linux.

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
