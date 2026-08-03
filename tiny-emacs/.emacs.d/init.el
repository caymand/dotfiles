(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
;; Comment/uncomment this line to enable MELPA Stable if desired.  See `package-archive-priorities`
;; and `package-pinned-packages`. Most users will not need or want to do this.
;;(add-to-list 'package-archives '("melpa-stable" . "https://stable.melpa.org/packages/") t)
(package-initialize)
(global-company-mode t)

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
(vertico-mode)
(setq split-width-threshold 160)
;; Optionally use the `orderless' completion style.
(use-package orderless
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package consult
  :ensure t
  :bind (:map project-prefix-map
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

(when (eq system-type 'darwin)  
  (setq backup-directory-alist `(("." . "~/Library/emacs/")))
  (setq mac-pass-command-to-system nil))

;; Absolutelt essential for docview - need mupdf-tools
(setq doc-view-mupdf-use-svg (image-type-available-p 'svg))

(setq backup-directory-alist '(("." . "~/.local/tmp/emacs/")))

(setq confirm-kill-emacs 'yes-or-no-p)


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
 '(package-selected-packages nil)
 '(tool-bar-mode nil))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
