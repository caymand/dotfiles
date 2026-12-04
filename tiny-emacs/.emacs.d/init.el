(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
;; Comment/uncomment this line to enable MELPA Stable if desired.  See `package-archive-priorities`
;; and `package-pinned-packages`. Most users will not need or want to do this.
;;(add-to-list 'package-archives '("melpa-stable" . "https://stable.melpa.org/packages/") t)
(package-initialize)

;; Needed on a fresh machine so the `:ensure t' declarations below can install.
(unless package-archive-contents
  (package-refresh-contents))

;; PACKAGES
;; Every package this config needs is declared here with `:ensure t', so a
;; fresh checkout installs everything on first launch.  Don't rely on
;; `package-selected-packages' for this — Custom rewrites it per-machine.
;; which-key is not listed: it ships with Emacs 30.

(use-package company
  :ensure t
  :init (global-company-mode t))

(use-package vertico
  :ensure t
  :init (vertico-mode))

;; Optionally use the `orderless' completion style.
(use-package orderless
  :ensure t
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package consult
  :ensure t
  :bind (([remap imenu] . consult-imenu)
         :map project-prefix-map
         ("g" . consult-ripgrep)
         ("f" . consult-fd))
  :init
  (with-eval-after-load 'project
    (setq project-switch-commands
          '((consult-fd "Find file" ?f)
            (consult-ripgrep "Find regexp" ?g)
            (project-dired "Dired" ?d)
            (project-vc-dir "VC-Dir" ?v)
            (project-eshell "Eshell" ?e)))))

(use-package magit
  :ensure t
  :defer t)

(use-package vterm
  :ensure t
  :defer t)

;; Both used interactively via M-x, not wired into any hook or keymap here.
;; projectile-mode is deliberately left off — project.el drives the
;; project-prefix-map bindings above.
(use-package projectile
  :ensure t
  :defer t)

(use-package flycheck
  :ensure t
  :defer t)

(use-package rust-mode
  :ensure t
  :mode "\\.rs\\'")

(use-package markdown-mode
  :ensure t
  :mode ("\\.md\\'" "\\.markdown\\'"))

(use-package nix-mode
  :ensure t
  :mode "\\.nix\\'")

(use-package yaml-mode
  :ensure t
  :mode ("\\.yml\\'" "\\.yaml\\'"))

(add-to-list 'load-path "~/.emacs.d/elisp/")

(require 'modes)
(require 'lib)

;; Visual
;; (my-theme)
(add-hook 'after-init-hook (lambda () (load-theme 'my-theme t)))
(setq-default indent-tabs-mode nil)
(setq grep-command "rg --no-heading -nH ")
(setq grep-find-command "rg --no-heading --hidden ")
(setq column-number-mode t)
(when (eq system-type 'darwin)
  (set-face-attribute 'default nil :font "Iosevka" :height 160))
(when (eq system-type 'gnu/linux)
  (set-face-attribute 'default nil :font "Liberation Mono" :height 110)
  (tool-bar-mode 0))

;; (when (eq system-type 'darwin)
;;   (set-face-attribute 'default nil :font "Liberation Mono" :height 160))
(setq split-width-threshold 160)

(when (eq system-type 'darwin)
  (setq backup-directory-alist `(("." . "~/Library/emacs/")))
  (setq mac-pass-command-to-system nil))

;; Absolutelt essential for docview - need mupdf-tools
(setq doc-view-mupdf-use-svg (image-type-available-p 'svg))

(setq backup-directory-alist '(("." . "~/.local/tmp/emacs/")))

(setq confirm-kill-emacs 'yes-or-no-p)

;; Super+W in Hyprland sends a close request, which lands in
;; `handle-delete-frame'. That deletes the frame without asking whenever
;; another frame counts as visible (always true under the daemon), so
;; ask here instead. `confirm-kill-emacs' is bound to nil so the last
;; frame doesn't ask twice.
(defun my/confirm-delete-frame (orig event)
  (when (y-or-n-p "Luk Emacs-vinduet? ")
    (let ((confirm-kill-emacs nil))
      (funcall orig event))))
(advice-add 'handle-delete-frame :around #'my/confirm-delete-frame)


;; KEYS
(keymap-global-set "C-c c c" 'compile)

;; Dired
(setq dired-dwim-target t)

;; Spell checking — use aspell for both ispell and flyspell
(setq ispell-program-name "aspell")
(setq ispell-really-aspell t)
(setq ispell-extra-args '("--sug-mode=ultra"))

; Modes
(which-key-mode)
(global-auto-revert-mode)

;; Highlight TODO and NOTE in prog-mode
(add-hook 'prog-mode-hook
          (lambda ()
            (font-lock-add-keywords
             nil
             '(("\\<TODO\\>" 0 '(:foreground "red" :weight bold) t)
               ("\\<NOTE\\>" 0 '(:foreground "green" :weight bold) t)))))

;; Environment 
(when (eq system-type 'windows-nt)
  (setenv "PATH" (concat "C:/Program Files/Git/usr/bin;" (getenv "PATH"))))

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(column-number-mode t)
 '(custom-safe-themes
   '("154f28af035a174faf204951c917839d6ccd36eff0ce3b9dac6645e227c95218"
     "a7caa1550426925ff8bf2dd166695acdeb575d083a70337d80aa64516dccca17"
     "252d1b74c5218e66164a77be7deb3156904df758784dcfbf7205978d9f63dfa3"
     "5b979369d23bbe35fb0ea478d1f3845ad2cc9af257b63194b469b970fdf64437"
     "25ec1838689d7b01b3289d4a0dea5ddd50585e743fa6b184aaf033a901a61424"
     "44c767eddd85bffb1abda7a4e3191f5e36e258be440e211522791f9f638ac53e"
     default))
 '(package-selected-packages
   '(auto-complete company consult f flycheck magit markdown-mode
                   nix-mode orderless projectile ripgrep rust-mode
                   vertico vterm yaml-mode))
 '(tool-bar-mode nil))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
