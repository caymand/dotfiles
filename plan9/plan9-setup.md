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
                               images to sysopen, ~ and $home paths expanded,
                               include basic (web links: $BROWSER, set in plumber.service),
                               Claude session ids to Claudewin, git hashes to gitshow
        acme.layout            hand-written layout and font: acme -l ~/lib/acme.layout
        acme.dump              saved acme state: acme -l ~/lib/acme.dump
      bin/          -> ~/bin   scripts that are not rc (sh and so on)
        pdfview                open PDF/PS in the system viewer (Preview / xdg-open)
        sysopen                open a file in its default app (open / xdg-open)
        browser                $BROWSER for the plumber's web links: xdg-open with system tools first
        p9font2ttf             Plan 9 bitmap .font -> traced TrueType (uv script: fonttools,
                               potracer); lucsans built with it lives in
                               ~/.local/share/fonts/lucsans-plan9, as
                               /mnt/font/LucidaSansPlan9-{Regular,Bold,Italic}/. The B&H
                               licence forbids redistribution: keep the .ttf files out of git
        rc/         -> ~/bin/rc   rc scripts
          arun                 start acme (reads ~/lib/env): GoMono, Lucida Grande on macOS; optional size first (arun 14), the rest go to acme
          gitshow              show a git commit in acme (the plumbing rule for hashes)
          Tagclock             clock in the tag of the window it is run from
          Claudewin            a Claude session in an acme window (claudefs runs it)
          Refs                 plumb every path / man reference on stdin (acme: >Refs)
      launchd/plan9.plumber.plist   macOS: start the plumber at login (linked by hand)
      launchd/plan9.claudefs.plist  macOS: start claudefs at login
      systemd/plumber.service       Linux: the same as a systemd user service
      systemd/claudefs.service      Linux: claudefs as a systemd user service
      .claude/skills/plan9/         Claude Code skill: an overview of this setup (~/.claude/skills)
      CLAUDE.md, plan9-setup.md     docs; not stowed
      .stow-local-ignore            keeps the docs, launchd/ and systemd/ out of ~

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
   on Claudewin finds ~/bin/rc/Claudewin. (macOS file names ignore case:
   a script named Claude would lose to the claude CLI, earlier in PATH.)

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
   start ~/bin/pdfview and ~/bin/sysopen.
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

6. Start acme with `arun`. It uses GoMono for the fixed font
   (macOS: `brew install --cask font-go`) and, on macOS, Lucida Grande
   (a system font) for the variable one; GoMono for both elsewhere. The
   size is 13 points on macOS and 11 elsewhere, or the size given as the
   first argument (`arun 14`); any other arguments go on to acme
   (`arun 14 -l ~/lib/acme.dump`, but -l's file sets its own fonts,
   see Notes). acme.layout and
   acme.dump hard-code /Users/kris paths; adjust on Linux. arun does
   not mount acme (acme -m): acme stats a mount point when it lists the
   directory holding it, so a look at /n would wait on acme itself
   through 9pfuse and deadlock. Use `9p ls acme`, `9p read acme/index`.

## claudefs: Claude sessions as files

claudefs (source and full docs: ~/src/fileseverywhere/claudefs) is a
9P server that serves Claude Code's sessions: /n/claude/index lists them all,
/n/claude/clone opens one, and /n/claude/<id>/ exists while one is open
and runs it (claude -p). It posts itself as `claude` in
the name space directory, next to acme and plumb.

    git clone https://github.com/caymand/fileseverywhere ~/src/fileseverywhere
    cd ~/src/fileseverywhere/claudefs && go install .

Start it at login like the plumber:

    macOS:  ln -s ~/src/dotfiles/plan9/launchd/plan9.claudefs.plist ~/Library/LaunchAgents/
            launchctl bootstrap gui/$(id -u) ~/Library/LaunchAgents/plan9.claudefs.plist
    Linux:  ln -s ~/src/dotfiles/plan9/systemd/claudefs.service ~/.config/systemd/user/
            systemctl --user daemon-reload && systemctl --user enable --now claudefs

- Claudewin is the acme window onto a session. See CLAUDE.md.
- Its own clients (Claudewin) speak 9P to it
  (`9p read claude/...`), on macOS and Linux alike (next section).
- The service runs `claudefs -m /n/claude`, so it also mounts
  itself on /n/claude with 9pfuse, as plan9port's servers do (fontsrv -m,
  acme -m). /n/claude is then a directory: ls, grep and acme open it
  directly. claudefs unmounts when it is stopped and clears a mount a
  crashed run left when it starts again. Once, as root:
  `sudo mkdir /n && sudo chown $USER /n` (Plan 9 keeps mounted file
  trees in /n); claudefs makes /n/claude itself.
- acme shows /n/claude like any directory: right-click /n/claude, then
  index; right-click an id there to open it in Claudewin. macOS needs macFUSE for the mount, and /n in
  /etc/synthetic.conf, as / is read-only there: the line `n<TAB>Users/kris/n`
  makes /n a link to ~/n (`mkdir ~/n`); a reboot, or
  `/System/Library/Filesystems/apfs.fs/Contents/Resources/apfs.util -t`,
  creates it. The launchd plist passes -m /n/claude, and a PATH so
  launchd finds 9pfuse; without /n the mount fails and is logged in
  /tmp/plan9.claudefs.log, and claudefs runs on.

## File servers: programs speak 9P

This is how plan9port itself is meant to be used (intro(4)): Unix has
no mount driver and no private name spaces, so 9P clients do not go
through open/read on mounted files; they talk 9P to the server.

    9p read claude/index           a program (9p, a script, a Go
        |                          client, acme, plumber, fontsrv)
        |  9P messages             dials the server itself
    $NAMESPACE/claude              Unix socket: the server's post,
        |                          the plan9port version of /srv/claude
    claudefs                       answers the 9P messages

- The name space directory (`namespace`, /tmp/ns.$USER.$DISPLAY) is
  the name space: one socket per server. plumb, acme, claude and any
  server written later are reached the same way. A server only posts
  its socket; it knows nothing about mounting.
- Clients: `9p read|write|ls service/path` from rc, the 9pclient
  library in C (nsmount), 9fans.net/go/plan9/client in Go. Claudewin
  works this way, so the same script runs on macOS and Linux.
- Starting servers: one plain service per server that should always
  run (launchd on macOS, systemd user units on Linux). It only starts
  the program.
- Remote servers enter the same name space and then look local:
  `srv tcp!host name` (srv(4)) dials a 9P server and posts it;
  `import -s claude host` (import(4)) brings a plan9port service from
  another machine over ssh; `9import` does it from a Plan 9 exportfs.
  Where a server runs does not matter to its clients.

Limits:

- acme and Unix programs (ls, grep, also plan9port's: lib9 opens files
  with Unix open) do not speak 9P. For them a server is mounted, as a
  layer on top: the server mounts itself with `-m mtpt`, which runs
  9pfuse on its own socket (post9pservice in src/lib9/post9p.c; plan9port's
  servers, claudefs too). 9pfuse needs no root. It does not notice
  by itself that the server is gone (on Linux only at the next access),
  so a server that mounts itself also unmounts when it stops. Russ Cox has said plan9port works better with FUSE
  than with the kernel's 9p module, which needs root.
- Fonts are a special case, not 9P: libdraw's openfont opens
  /mnt/font/... and, if that fails, runs `fontsrv -pp path` and reads
  its output (src/libdraw/openfont.c). `fontsrv -m /mnt/font` makes it a
  real directory.
- A cpu server (running programs elsewhere that see this machine's
  files, screen and plumber, /mnt/term) needs private name spaces, so
  plan9port cannot do it. That is Plan 9 / 9front with drawterm.
  The nearest here: ssh, with `import -x` to lend the remote side the
  local plumber (see the example in import(4)).

## acme.dump

Save the current acme state with `Dump` followed by the absolute path of
the repository file, in acme's top tag, e.g.
`Dump /Users/kris/src/dotfiles/plan9/lib/acme.dump`, then commit.
Scratch windows like /+claude are not saved.

Give the repository path, not ~/lib/acme.dump: Dump writes a temporary
file and renames it over the target, which would replace the stow link
with a plain file.

## Plan 9 manual section 5 (9P)

~/brain/plan9 is a 9P/Plan 9 reading guide with papers in docs/.
docs/plan9, Plan 9's own documentation, is not in git; fetch it once
(~/brain/plan9/README.md, "About these files"):

    git clone https://github.com/caymand/brain ~/brain
    cd ~/brain/plan9
    git clone --filter=blob:none --sparse https://github.com/plan9foundation/plan9 docs/plan9
    cd docs/plan9 && git sparse-checkout set sys/doc sys/man && git checkout ed1a9c2

Then link its section 5 into plan9port so walk(5), read(5) and so on
plumb into acme:

    mkdir $PLAN9/man/man5
    ln -s ~/brain/plan9/docs/plan9/sys/man/5/* $PLAN9/man/man5/

It has to be a real directory of linked files: plan9port's `test -d`
does not follow symlinks.

## Notes

- plan9port's `page` cannot render PDFs with Ghostscript 10+ (gs removed
  putdeviceprops). PDFs go to pdfview, images to sysopen.
- acme reconnects to the plumber every 2 seconds (plumbthread in
  acme/look.c), so the plumber can be restarted, or start after acme,
  without restarting acme. Update the rules of a running plumber with
  `cat $HOME/lib/plumbing | 9p write plumb/rules`.
- acme ignores $font. Fonts come from -f/-F, but with -l lines 2-3 of
  the loaded file win over -f/-F, so `arun -l file` uses the file's fonts.
- `B file` writes to a sam FIFO (/tmp/.sam.$USER) if it exists and hangs
  if sam is not running. Delete a stale FIFO.
- On macOS, middle-click is Option+click and right-click is Cmd+click.
