(provide 'modes)

;; Eglot
;; csharp-ls (dotnet tool, ~/.dotnet/tools) replaces OmniSharp. Eglot's own
;; default for csharp-mode is OmniSharp, so the entry has to be added explicitly.
;; The solution is the one at the project root, named rather than searched for:
;; left to search, csharp-ls walks every subdirectory, finds one per worktree
;; under .claude/worktrees, and loads whichever has the most projects.
(defun my/csharp-ls-contact (_interactive project)
  (let ((sln (car (directory-files (project-root project) t "\\.slnx?\\'"))))
    (if sln
        (list "csharp-ls" "--solution" sln)
      (list "csharp-ls"))))

(with-eval-after-load 'eglot
  (add-to-list 'eglot-server-programs
               '((csharp-mode csharp-ts-mode) . my/csharp-ls-contact)))

;; C#
(defun my/setup-csharp-path ()
  (let ((dotnet-tools (expand-file-name "~/.dotnet/tools")))
    (add-to-list 'exec-path dotnet-tools)
    (setenv "PATH" (concat dotnet-tools path-separator (getenv "PATH")))
    (setenv "DOTNET_ROOT" (expand-file-name "~/.local/share/mise/dotnet-root"))))

;; Only auto-newline braces for: if/else/while/for bodies (substatement-open),
;; class/struct/interface definitions, and function/method definitions.
;; Anything not listed here → no automatic newline around the brace.
(c-add-style "my-csharp-style"
             '("bsd"
               (c-basic-offset . 4)
               ;; Note: CC Mode's default action for a context NOT in this alist
               ;; is (before after) — i.e. newlines both sides. So to limit
               ;; auto-newline to a small set, we must explicitly list everything
               ;; else with an empty action list to suppress it.
               (c-hanging-braces-alist
                ;; auto-newline for:
                (defun-open before after)
                (defun-close before after)
                (class-open before after)
                (class-close before after)
                ;; explicitly suppress (empty action = no newlines):
                (brace-list-open)
                (brace-list-close)
                (brace-list-intro)
                (brace-list-entry)
                (brace-entry-open)
                (inline-open)
                (inline-close)
                (block-open)
                (block-close)
                (substatement-open)
                (statement-case-open)
                (statement-cont)
                (namespace-open)
                (namespace-close)
                (arglist-cont-nonempty)
                (arglist-intro)
                (arglist-close))
               (c-offsets-alist
                (statement-case-intro . +)
                (case-label . +))))

(add-hook 'csharp-mode-hook
  (lambda ()
    (font-lock-add-keywords 'csharp-mode
                            '(("\\<var\\>" 0 font-lock-keyword-face t)) t)
    (my/setup-csharp-path)
    (c-set-style "my-csharp-style")
    (setq-local eglot-ignored-server-capabilities '(:inlayHintProvider))))

;; Haskell
;; TBD

;; rust...
;; rust-mode is declared with `:ensure t' in init.el; requiring it here would
;; error on a fresh machine, since modes.el loads before packages are installed.


;; C/C++/CUDA

(if (eq system-type 'windows-nt)
    (setq build-file "build.bat")
  (setq build-file "build.sh"))

(defun compile-bat ()
  "Finds the build file and runs the build file in its directory.
When done, cd back to original directory"
  (interactive)
  (let ((build-file-dir (locate-dominating-file "." build-file)))
    (if build-file-dir
        (let ((default-directory build-file-dir))          
          (compile build-file)
          (other-window 1)
          ;; This makes go to build error/warning work
          (setq default-directory (concat build-file-dir "/build"))))))

;; hanging-braces-alist controls newlines
(c-add-style "my-cpp-style"
	     '("bsd"
	       (c-basic-offset . 4)   ; 4 space indentation
               (c-hanging-braces-alist
                (brace-list-open)
                (brace-list-close))
	       (c-offsets-alist
		(statement-case-intro . +)
		(case-label . +))		
	       ;; (c-offsets-alist
	       ;; 	(substatement-open . 0)
	       ;; 	(inline-open . 0)
	       ;; 	(block-open . 0)
	       ;; 	(defun-open . 0)
	       ;; 	(brace-list-open . 0))
	       ;; (c-hanging-semi&comma-criteria no-newline-semicolon)
               ))

(add-hook 'c-mode-common-hook (lambda ()
				(c-toggle-auto-newline 1)
				(c-set-style "my-cpp-style")))

(add-hook 'c++-mode-hook (lambda ()
			   (keymap-local-set "C-c C-c" 'compile-bat)))

(add-to-list 'auto-mode-alist '("\.cu$" . c++-mode))











      
