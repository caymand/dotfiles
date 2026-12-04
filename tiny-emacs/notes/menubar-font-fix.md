# Emacs Menu Bar Font Size on Linux

## Problem

On Linux with GTK-based Emacs, the menu bar has a much larger font than the buffer text.

Attempting to fix it via Emacs face attributes has no effect:

```elisp
;; This does NOT work on GTK Emacs — GTK controls the menu bar, not Emacs
(set-face-attribute 'menu nil :font "Liberation Mono" :height 160)
```

## Root Cause

On GTK builds of Emacs, the menu bar is rendered by GTK, not by Emacs itself.
Emacs face attributes for the `menu` face are ignored for the actual menu bar widget.

## Solutions

### Option A: Disable the menu bar (chosen solution)

```elisp
(menu-bar-mode 0)
```

Simple and clean — no menu bar, no problem.

### Option B: Override via GTK CSS

Create `~/.config/gtk-3.0/gtk.css`:

```css
menubar, menuitem {
  font-family: "Liberation Mono";
  font-size: 16pt;  /* matches :height 160 in Emacs */
}
```

Requires restarting Emacs to take effect. May need size tuning depending on DPI.
