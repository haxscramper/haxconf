;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

(setq user-full-name "haxscramper"
      user-mail-address "haxscramper@gmail.com")

;; (defun hax/message-to-stdout (format-string &rest args)
;;   "Print the formatted message to stdout."
;;   (let ((msg (apply #'format-message format-string args)))
;;     (princ (concat msg "\n") #'external-debugging-output)))

;; (advice-add 'message :after #'hax/message-to-stdout)

;; (defun hax/error-to-stderr (error-symbol data)
;;   "Print Lisp errors to stderr."
;;   (when (memq error-symbol '(error user-error))
;;     (princ
;;      (concat
;;       (error-message-string (cons error-symbol data))
;;       "\n")
;;      #'external-debugging-output)))

;; (advice-add 'signal :before #'hax/error-to-stderr)

;; (defun hax/warning-to-stderr (_type message &rest _args)
;;   "Print warning MESSAGE to stderr."
;;   (princ (concat message "\n") #'external-debugging-output))

;; (advice-add 'display-warning :after #'hax/warning-to-stderr)

;; (setq shell-file-name (executable-find "sh"))


(setq doom-font (font-spec :family "Iosevka" :size 18)
      doom-unicode-font (font-spec :family "Noto Sans Mono" :size 18)
      doom-serif-font doom-font
      doom-variable-pitch-font doom-font
      doom-theme 'doom-city-lights
      doom-emoji-fallback-font-families '("Apple Color Emoji"
                                          "Segoe UI Emoji"
                                          "Noto Color Emoji"
                                          "Noto Emoji")

      doom-symbol-fallback-font-families '("Segoe UI Symbol"
                                           "Apple Symbols"
                                           "Noto"))

(load! "utils.d/logging.el")
(load! "utils.d/pure.el")

(hax/log "startup %s" "message" :print-stdout)

(defun hax/counsel-fonts ()
  "Show a list of all supported font families for a particular frame.

You can insert or kill the name of the selected font."
  (interactive)
  (let ((current-font
         (symbol-name (font-get (face-attribute 'default :font) :family))))
    (ivy-read "Font: " (delete-dups (font-family-list))
              :preselect current-font
              :require-match t
              :history 'counsel-fonts-history
              :caller 'hax/counsel-fonts)))

(defun hax/buffer-face-mode-variable ()
  "Set current buffer fase to a different configuration"
  (interactive)
  (setq buffer-face-mode-face `(:family ,(hax/counsel-fonts)))
  (buffer-face-mode))


(after! unicode-fonts
  ;; Otherwise unicode fonts are not properly set in the configuration, and
  ;; text does not loop properly (uses default fallback consolas)
  (setq doom-unicode-font doom-font))


;; `:ui unicode' does it's own fontset configuration, so I have to hack
;; this in like suggested on issue
;; https://github.com/hlissner/doom-emacs/issues/3298
(defadvice! add-my-font-config (&rest _) :after #'unicode-fonts--setup-1
  ;; Everson mono can be installed from aur as `ttf-everson-mono' (font
  ;; page is https://www.evertype.com/emono/)
  (set-fontset-font "fontset-default" 'mathematical "Everson Mono"))


(setq +file-templates-dir (expand-file-name "templates" (dir!)))

(defun hax/in-snippet-file (path)
  (s-contains? "doom/snippets" path))

(defun hax/init-file-templates()
  (interactive)
  (setq +file-templates-alist '())
  (set-file-template! "/readme\\.org$" :trigger "__readme.org" :mode 'org-mode)
  (set-file-template! "\\.el$" :trigger "__" :mode 'emacs-lisp-mode)
  (set-file-template! "\\.sh$" :trigger "__" :mode 'sh-mode)
  (set-file-template! "\\.pro$" :trigger "__" :mode 'qt-pro-mode)
  (set-file-template! "\\.puml$" :trigger "__" :mode 'plantuml-mode)
  (set-file-template! "\\.cpp$" :trigger "__" :mode 'cpp-mode)
  (set-file-template! "\\.py$" :trigger "__" :mode 'python-mode)
  (set-file-template! "" :when 'hax/in-snippet-file :trigger "__default" :mode 'snippet-mode)
  (set-file-template! "Taskfile\\.yaml$"
    :trigger "__Taskfile.yaml" :mode 'yaml-mode)
  (set-file-template! "CMakeLists\\.txt" :trigger "__" :mode 'cmake-mode)
  (when (boundp 'yas-minor-mode) (when yas-minor-mode (yas-reload-all))))

(hax/init-file-templates)

(defun tree-repr (item)
  "Return tree representation of the item's structure"
  (let ((tyof (type-of item))
        (name (symbol-name tyof)))
    (case tyof
      ("vector" "vector")
      (t name))))

(defun hax/c++-rotate-infix ()
  "Rotate arguments of the current infix expression"
  ;; TODO expression can also be 'rotated', but that would require lookup
  ;; map.
  (interactive)
  (let* ((infix (tree-sitter-node-at-point 'binary_expression)))
    (if (not infix) (message "No infix node found at current position")
      (let* ((lhs (tsc-get-child-by-field infix :left))
             (rhs (tsc-get-child-by-field infix :right))
             (r-rhs (tsc-node-range rhs))
             (r-lhs (tsc-node-range lhs))
             ;; Infix operators are not named child nodes for most language
             ;; parsers.
             (op  (tsc-get-nth-child infix 1))
             ;; Remember infix element position to jump to it immediately.
             (pos (+ 1
                     (aref r-lhs 0)
                     (- (aref r-rhs 1) (aref r-rhs 0))))
             ;; Adding extra spacing here because tree-sitter nodes don't
             ;; include whitespace character in their boundaries.
             (text (format "%s %s %s"
                           (tsc-node-text rhs)
                           (tsc-node-text op)
                           (tsc-node-text lhs))))
        ;; Get full range of infix elements
        (save-excursion
          (delete-region (aref r-lhs 0) (aref r-rhs 1))
          (insert text))
        (goto-char pos)))))

(load! "evil-main.el")
(load! "evil-edit.el")

;; Load helper functions for working with selections, indentation and other
;; elements. They are used later on in different keybindings for various modes.
(load! "lib/selections.el")
(load! "lib/strings.el")
(load! "lib/indentation.el")
(load! "lib/fontlock.el")
(load! "lib/searches.el")

;; Language-specific configuration files.
(load! "lang-nim.el")
(load! "lang-elvish.el")
(load! "lang-lisp.el")
(load! "lang-eshell.el")
(load! "lang-base.el")
(load! "lang-c.el")
(load! "lang-org.el")
(load! "lang-llm.el")
(load! "lang-plantuml.el")
(load! "lang-latex.el")
(load! "lang-drawio.el")
(load! "lang-inkscape.el")
(load! "lang-snippets.el")
(load! "souffle-ts-mode.el")
(load! "ob-souffle.el")

(setq major-mode-remap-alist
      '((c-mode . c-ts-mode)
        (c++-mode . c++-ts-mode)
        (c-or-c++-mode . c-or-c++-ts-mode)))

(load! "config-editing.el")
(load! "temp-settings.el")

(setq confirm-kill-emacs nil)

(after! evil-mc
  (global-evil-mc-mode t))

(global-company-mode -1)
(global-so-long-mode -1)
(setq so-long-threshold 1000000000000)
(setq so-long-target-modes '())

;; Use `C-c C-return' to annotate single lines in the commit message. Maybe
;; this can somehow be integrated with github review (read the anotations
;; from the commit message and add them as review on github instead of
;; going there and repeating the process manually)
(defvar hax/last-commit-section nil)

(defun hax/magit-insert-section-location ()
  (interactive)
  (let* ((msg-buffer (get-buffer "COMMIT_EDITMSG"))
         (hunk (magit-diff-visit--hunk)))
    (when (and msg-buffer hunk)
      (let* ((goto-worktree nil)
             (window (get-buffer-window msg-buffer))
             (file (magit-file-relative-name (magit-file-at-point t t)))
             (goto-from (magit-diff-visit--goto-from-p hunk goto-worktree))
             (line (magit-diff-hunk-line hunk goto-from)))
        (setq hax/last-commit-section (list (current-buffer) (point)))
        (select-window window)
        (goto-char (line-end-position))
        (insert "\n")
        (insert (format "- %s:%s :: " file line))
        (evil-insert-state 1)
        (save-excursion (insert "\n"))))))

(defun hax/return-to-section-location ()
  (interactive)
  (when hax/last-commit-section
    (let* ((buffer (nth 0 hax/last-commit-section))
           (pos (nth 1 hax/last-commit-section)))
      (select-window (get-buffer-window buffer))
      (goto-char pos))))

(map!
 :map magit-diff-mode-map
 :n "C-c <C-return>" #'hax/magit-insert-section-location)

(map!
 :map with-editor-mode-map
 :ni "C-c <C-return>" #'hax/return-to-section-location)

(defun hax/git-commit-hook ()
  (interactive)
  (set-fill-column 75))

(defun hax/buffer-associated-image ()
  "Get image associated with the buffer file, if such image exists"
  (let* ((file (buffer-file-name)))
    (cond
     ((member (f-ext file) '("png" "gif" "svg" "jpg" "jpeg"))
      (buffer-file-name))
     ((f-exists? (f-swap-ext file "png")) (f-swap-ext file "png"))
     ((f-exists? (f-swap-ext file "jpg")) (f-swap-ext file "jpg"))
     ((f-exists? (f-swap-ext file "svg")) (f-swap-ext file "svg"))
     ((f-exists? (f-swap-ext file "jpeg")) (f-swap-ext file "jpeg"))
     ((f-exists? (f-swap-ext file "gif")) (f-swap-ext file "gif"))
     (t (error (format "Could not find image associted with %s" file))))))


(defun hax/open-in-sxiv ()
  "Open image associated with current buffer in the sxiv"
  (interactive)
  (start-process
   "process" "*Sxiv buffer*" "sxiv" (hax/buffer-associated-image)))


(defun hax/open-in-zathura ()
  "Open image associated with current buffer in the zathura pdf reader"
  (interactive)
  (start-process
   "process" "*Zathura buffer*" "zathura"
   (f-swap-ext (buffer-file-name) "pdf")))

(defun hax/list-window-splits ()
  (interactive)
  (let ((result ""))
    (dolist (frame (frame-list))
      (select-frame frame)
      (let ((frame-id (frame-parameter frame 'outer-window-id)))
        (walk-windows
         (lambda (win)
           (let ((edges (window-edges win)))
             (setq result
                   (concat
                    result
                    (format "%s,%d,%d,%d,%d\n"
                            frame-id
                            (nth 0 edges)
                            (nth 1 edges)
                            (nth 2 edges)
                            (nth 3 edges))))))
         nil frame)))
    result))

(defun hax/select-window-split-by-position (frame-id left top right bottom)
  (interactive)
  (let ((target-frame nil)
        (target-window nil))
    (dolist (frame (frame-list))
      (when (string= (frame-parameter frame 'outer-window-id) frame-id)
        (setq target-frame frame)))
    (if (not target-frame)
        (error "Frame with ID %s not found" frame-id)
      (walk-windows
       (lambda (win)
         (let ((edges (window-edges win)))
           (when (and (= (nth 0 edges) left)
                      (= (nth 1 edges) top)
                      (= (nth 2 edges) right)
                      (= (nth 3 edges) bottom))
             (setq target-window win))))
       nil target-frame)
      (if (not target-window)
          (error "Window with edges (%d,%d,%d,%d) not found in frame %s"
                 left top right bottom frame-id)
        (progn
          (message "select OK %s" target-window)
          (select-frame-set-input-focus target-frame)
          (set-frame-selected-window target-frame target-window)
          ;; (select-window target-window)
          )))))

(after! magit
  (setq git-commit-major-mode 'org-mode)
  (add-to-list 'magit-no-confirm 'stage-all-changes)
  (remove-hook 'server-switch-hook 'magit-commit-diff)
  (add-to-list 'git-commit-setup-hook 'hax/git-commit-hook)
  (defun hax/magit-force-push-current ()
    "random documentation string if krux ever wants to get any
more nitpickery about stuff I write in my configuration files."
    (interactive)
    (magit-git-command
     (format "git push origin %s"
             (magit-get-current-branch))))


  (map! :leader
        :desc "new commit"
        :nv "gcc" (cmd! (magit-stage-modified)
                        (magit-commit-create))
        :desc "new commit and push"
        :nv "gcC" (cmd! (magit-stage-modified)
                        (magit-commit-create)
                        (hax/magit-force-push-current))
        ;; This shortcut actually turned out to be a pretty interesting
        ;; addition - it is now /very/ easy to run incremental commentary
        ;; on the changes you do in the code, instead of trying to come up
        ;; with one large commit message at the end.
        :desc "amend commit"
        :nv "gca" (cmd! (magit-git-command) (magit-commit-amend))
        :desc "amend commit without staging"
        :nv "gcA" (cmd! (magit-commit-amend))
        ;; For small feature branches it is easier to repeatedly extend the
        ;; same commit to keep the changes small, instead of having to do
        ;; the squash at the very end.
        :desc "extend commit"
        :nv "gce" (cmd! (magit-stage-modified) (magit-commit-extend))
        :desc "extend commit and force push"
        :nv "gcE" (cmd!
                   (magit-stage-modified)
                   (magit-git-command
                    (format "git commit --amend --no-edit && git push origin %s"
                            (magit-get-current-branch)))
                   ;; (push 'amend-published magit-no-confirm)
                   ;; (magit-commit-extend)
                   ;; (pop magit-no-confirm)
                   ;; (hax/magit-force-push-current)
                   )
        :desc "force push current to origin"
        :nv "gcP" #'hax/magit-force-push-current))


(after! xref
  (setq-default xref-backend-functions '(etags--xref-backend t)))

(after! keycast
  (define-minor-mode keycast-mode
    "Show current command and its key binding in the mode line."
    :global t
    (if keycast-mode
        (add-hook 'pre-command-hook 'keycast--update t)
      (remove-hook 'pre-command-hook 'keycast-mode-line-update)))

  (setq keycast-substitute-alist
        '((evil-next-line nil nil)
          (evil-previous-line nil nil)
          (next-line nil nil)
          (previous-line nil nil)
          (evil-next-visual-line nil nil)
          (evil-previous-visual-line nil nil)
          (evil-forward-char nil nil)
          (evil-backward-char nil nil)
          (ivy-done nil nil)
          (mouse-set-point nil nil)
          (org-self-insert-command nil nil)
          (self-insert-command nil nil)))

  (add-to-list 'global-mode-string '("" keycast-mode-line)))

(load! "lang-spelling.el")
(set-popup-rule! "*Telega Root*" :ignore t)
(set-popup-rule! "eshell" :ignore t :modeline t)
(set-popup-rule! "COMMIT_EDITMSG" :height 0.6)
(set-popup-rule! "scratch.org" :height 0.3)

(defun hax/telega-mode-hook ()
  (interactive)
  (setq
   telega-chat-fill-column 60
   telega-chat-use-markdown-version 1
   telega-chat-input-prompt "****\n")
  (doom/toggle-line-numbers)
  (map!
   :map telega-msg-button-map
   :nvi "k" nil
   :nvi "l" nil)
  (map!
   :map telega-chat-mode-map
   ;; FIXME this breaks 'ret' on the image preview selection
   :nvi [return] #'electric-newline-and-maybe-indent
   :nvi [C-return] #'telega-chatbuf-input-send
   :nvi [f7] (lambda (text)
               (interactive "scode: ")
               (insert (concat "`" (s-trim text) "` ")))))

(after! telega
  (add-hook 'telega-chat-mode-hook 'hax/telega-mode-hook))

(after! treesit
  (add-to-list 'treesit-language-source-alist
               '(souffle
                 "https://github.com/langston-barrett/tree-sitter-souffle")))


(set-formatter! 'html-tidy
  '("xmllint" "--pretty" "2" "-")
  :modes '(nxml-mode))

(set-formatter! 'html-tidy '("hax-htmlfmt.sh") :modes '(html-mode web-mode))

(set-formatter! 'asmfmt
  '("hax-asmfmt.sh")
  :modes '(asm-mode))

(set-formatter! 'shfmt
  '("shfmt"
    "-ci" ;; Switch cases will be indented.
    "-i" "4" ;; Indent: 0 for tabs (default), >0 for number of spaces.
    "-sr" ;; Redirect operators will be followed by a space.
    ("-ln" "%s" (pcase sh-shell (`bash "bash") (`mksh "mksh") (_ "posix")))))

(set-formatter! 'pyfmt
  '("yapf")
  :modes '(python-mode)
  )

(set-formatter! 'cmakefmt
  '("cmake-format"
    "--line-width" "75"
    "--command-case" "lower"
    "--keyword-case" "upper"
    "-")
  :modes '(cmake-mode))


(set-formatter! 'luafmt
  '("luafmt"
    "--stdin"
    "--line-width" "75"
    )
  :modes '(lua-mode))

(set-formatter! 'sqlfmt
  '("sqlformat" "-"
    "--keywords" "upper"
    "--identifiers" "lower"
    "--reindent"
    )
  )

(setq revert-without-query '(".*"))
(global-auto-revert-mode 1)

(defun hax/save-buffers-kill-emacs (&optional arg)
  "Don't prompt for useless shit, learn to clean up after yourself"
  (interactive "P")
  (save-all-buffers)
  (kill-emacs))

(fset 'save-buffers-kill-emacs 'hax/save-buffers-kill-emacs)


(defmacro defface-derive (name base doc &rest content)
  `(defface ,name '((t :inherit ,base ,@content)) ,doc))

(defmacro defface-t (name doc &rest content)
  (list 'defface name (list '\` (list (append (list 't) content))) doc))

(defface-t hl-todo-STYLE "STYLE"
           :foreground ,(doom-color 'yellow)
           :underline t)

(defface-derive hl-todo-IMPORTANT warning "IMPORTANT" :weight bold :underline t)
(defface-derive hl-todo-TODO warning "TODO" :weight bold :underline t)
(defface-derive hl-todo-FIXME error "FIXME" :weight bold :underline t)
(defface-derive hl-todo-HACK font-lock-constant-face "HACK" :weight bold :underline t)
(defface-derive hl-todo-REVIEW font-lock-keyword-face "REVIEW" :weight bold :underline t)
(defface-derive hl-todo-IDEA success "IDEA" :weight bold :underline t)
(defface-derive hl-todo-NOTE success "NOTE" :weight bold :underline t)
(defface-derive hl-todo-DONE success "DONE" :weight bold :underline t)
(defface-derive hl-todo-DEPRECATED font-lock-doc-face "DEPRECATED" :weight bold :underline t)
(defface-derive hl-todo-REFACTOR font-lock-comment-face "REFACTOR" :underline t)
(defface-derive hl-todo-BUG error "BUG" :weight bold :underline t)
(defface-derive hl-todo-MAYBE warning "MAYBE" :weight bold :underline t)
(defface-derive hl-todo-XXX font-lock-constant-face "XXX" :weight bold :underline t)
(defface-derive hl-todo-IMPLEMENT warning "IMPLEMENT" :underline t :slant italic)
(defface-derive hl-todo-DOC hl-todo-TODO "DOC")
(defface-derive hl-todo-ERROR error "ERROR")
(defface-derive hl-todo-WARNING warning "WARNING" :underline t :slant italic :overline t)
(defface-derive hl-todo-QUESTION warning "WARNING" :underline t :slant italic)
(defface-derive hl-todo-TEMP hl-todo-IDEA "TEMP")
(defface-derive hl-todo-NEXT hl-todo-TODO "NEXT" :foreground "red")
(defface-derive hl-todo-TEST hl-todo-TODO "TEST")


(defface-derive hl-todo-ASSUME warning "ASSUME" :underline t :slant italic)

(defvar-local hax/hl-todo--jit-cookie nil)
(defvar-local hax/hl-todo--keywords nil)

(defun hax/hl-todo--refresh-keywords ()
  (setq hax/hl-todo--keywords
        (sort (mapcar #'car hl-todo-keyword-faces)
              (lambda (a b) (> (length a) (length b))))))

(defun hax/hl-todo--word-constituent-p (char)
  (and char (or (eq (char-syntax char) ?w)
                (eq (char-syntax char) ?_))))

(defun hax/hl-todo--bounded-p (beg end)
  (and (not (hax/hl-todo--word-constituent-p (char-before beg)))
       (not (hax/hl-todo--word-constituent-p (char-after end)))))

(defun hax/hl-todo--face-at (word)
  (cdr (assoc word hl-todo-keyword-faces)))

(defun hax/hl-todo--unfontify (beg end)
  (remove-overlays beg end 'hax/hl-todo t))

(defun hax/hl-todo--fontify (beg end)
  (save-excursion
    (save-match-data
      (hax/hl-todo--unfontify beg end)
      (goto-char beg)
      (while (< (point) end)
        (skip-syntax-forward "^w_" end)
        (let ((wbeg (point)))
          (skip-syntax-forward "w_" end)
          (let ((wend (point)))
            (when (> wend wbeg)
              (let* ((word (buffer-substring-no-properties wbeg wend))
                     (face (hax/hl-todo--face-at word)))
                (when (and face (hax/hl-todo--bounded-p wbeg wend))
                  (let ((ov (make-overlay wbeg wend nil t nil)))
                    (overlay-put ov 'hax/hl-todo t)
                    (overlay-put ov 'evaporate t)
                    (overlay-put ov 'priority 10000)
                    (overlay-put ov 'face face)))))))))))

(defun hax/hl-todo--jit (beg end)
  (hax/hl-todo--fontify beg end))

(define-minor-mode hax/hl-todo-mode
  "Force TODO keyword highlighting with jit-lock overlays."
  :lighter " hax-todo"
  (if hax/hl-todo-mode
      (progn
        (hax/hl-todo--refresh-keywords)
        (setq hax/hl-todo--jit-cookie #'hax/hl-todo--jit)
        (jit-lock-register #'hax/hl-todo--jit)
        (jit-lock-refontify))
    (jit-lock-unregister #'hax/hl-todo--jit)
    (setq hax/hl-todo--jit-cookie nil)
    (hax/hl-todo--unfontify (point-min) (point-max))
    (jit-lock-refontify)))


(after! hl-todo
  (setq hl-todo-keyword-faces
        '(("TODO" . hl-todo-TODO)
          ("DONE" . hl-todo-DONE)
          ("DOC" . hl-todo-DOC)
          ("FIXME" . hl-todo-FIXME)
          ("HACK" . hl-todo-HACK)
          ("IDEA" . hl-todo-IDEA)
          ("NOTE" . hl-todo-NOTE)
          ("DEPRECATED" . hl-todo-DEPRECATED)
          ("REFACTOR" . hl-todo-REFACTOR)
          ("STYLE" . hl-todo-STYLE)
          ("BUG" . hl-todo-BUG)
          ("XXX" . hl-todo-XXX)
          ("XXXX" . hl-todo-XXX)
          ("xxx" . hl-todo-XXX)
          ("IMPLEMENT" . hl-todo-IMPLEMENT)
          ("IMPORTANT" . hl-todo-IMPORTANT)
          ("ASSUME" . hl-todo-ASSUME)
          ("QUESTION" . hl-todo-QUESTION)
          ("TEST" . hl-todo-TEST)
          ("WARNING" . hl-todo-WARNING)
          ("ERROR" . hl-todo-ERROR)
          ("TEMP" . hl-todo-TEMP)))

  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when hax/hl-todo-mode
        (hax/hl-todo--refresh-keywords)
        (jit-lock-refontify)))))

;; '(("TODO" . "#dc752f")
;;   ("NEXT" . "#dc752f")
;;   ("THEM" . "#2d9574")
;;   ("PROG" . "#4f97d7")
;;   ("OKAY" . "#4f97d7")
;;   ("REVIEW" . "#4f97d7")
;;   ("IDEA" . "#4f97d7")
;;   ("REFACTOR" . "#4f97d7")
;;   ("DONT" . "#f2241f")
;;   ("DOC" . "#f2241f")
;;   ;; ("FAIL" quote hax/face::nuclear)
;;   ("ERROR" . "#f2241f")
;;   ("TEST" quote hax/face::boxed::orange-bold-boxed)
;;   ("WARNING" quote hax/face::boxed::red-bold-boxed)
;;   ("IMPLEMENT" . "#f2241f")
;;   ("DONE" . "#86dc2f")
;;   ("NOTE" quote hax/face::boxed::green-bold-boxed)
;;   ("QUESTION" quote hax/face::boxed::dim-yellow-bold-boxed)
;;   ("MAYBE" quote hax/face::boxed::dim-yellow-bold-boxed)
;;   ("STYLE" quote hax/face::boxed::dim-yellow-bold-boxed)
;;   ("KLUDGE" quote hax/face::boxed::dim-yellow-bold-boxed)
;;   ("HACK" quote hax/face::boxed::dim-yellow-bold-boxed)
;;   ("TEMP" . "#9932cc")
;;   ("FIXME" quote hax/face::boxed::orange-bold-boxed)
;;   ("XXX" . "#a52a2a")
;;   ("XXXX" quote hax/face::boxed::red-bold-boxed)))

(winum-mode t)


(defun hax/ace-delete-window (&optional arg)
  "Ace delete window. If the universal prefix argument is used
then kill the buffer too."
  (interactive "P")
  (require 'ace-window)
  (aw-select
   " Ace - Delete Window"
   (lambda (window)
     (when (equal '(4) arg)
       (with-selected-window window
         (spacemacs/kill-this-buffer arg)))
     (aw-delete-window window))))

(setq aw-dispatch-always t)

(map!
 :leader
 :nv "w d"  #'hax/ace-delete-window
 )

(use-package! dogears
  :config
  (dogears-mode 1)
  :bind
  ("M-g d" . dogears-go)
  ("M-g r" . dogears-remember)
  ("M-g M-b" . dogears-back)
  ("M-g M-f" . dogears-forward)
  ("M-g M-d" . dogears-list)
  ("M-g M-D" . dogears-sidebar))

(defvar hax/org-goto-repository-cache (make-hash-table :test 'equal)
  "Cache for org file headings with file modification times.")

(defun hax/get-file-cache-key (file)
  "Get cache key for FILE based on modification time."
  (let ((mtime (file-attribute-modification-time (file-attributes file))))
    (cons file (float-time mtime))))

(defun hax/get-org-headings-cached (file project-root)
  "Get org headings for FILE with caching based on modification time."
  (let* ((cache-key (hax/get-file-cache-key file))
         (cached-entry (gethash (car cache-key) hax/org-goto-repository-cache)))

    ;; Check if cache is valid (file hasn't been modified)
    (if (and cached-entry
             (equal (car cached-entry) (cdr cache-key)))
        ;; Return cached candidates (make a copy to avoid circular references)
        (mapcar (lambda (candidate)
                  (cons (car candidate) (cdr candidate)))
                (cdr cached-entry))
      ;; File changed or not cached, parse and cache
      (let ((candidates '()))
        (with-temp-buffer
          (insert-file-contents file)
          (org-mode)
          (let ((outline-candidates (counsel-outline-candidates
                                     (cdr (assq 'org-mode counsel-outline-settings))
                                     (counsel-org-goto-all--outline-path-prefix))))
            ;; Process candidates with relative filename
            (dolist (candidate outline-candidates)
              (let* ((marker (cdr candidate))
                     (relative-filename (file-relative-name file project-root))
                     (display-text (concat relative-filename " " (car candidate)))
                     ;; Create completely new marker to avoid references
                     (new-marker (make-marker)))
                (set-marker new-marker (marker-position marker)
                            (find-file-noselect file))
                (push (cons display-text new-marker) candidates)))))

        ;; Cache the results with modification time
        (let ((final-candidates (nreverse candidates)))
          (puthash (car cache-key)
                   (cons (cdr cache-key) final-candidates)
                   hax/org-goto-repository-cache)
          ;; Return a fresh copy
          final-candidates)))))

(defun hax/counsel-org-goto-repository ()
  "Go to a different location in any org file in the current repository.
Uses caching to avoid re-parsing unchanged files."
  (interactive)
  (if-let ((project-root (projectile-project-root)))
      (let ((entries '())
            (org-files (directory-files-recursively project-root "\\.org$")))

        ;; Clean up cache for files that no longer exist
        (maphash (lambda (file _)
                   (unless (file-exists-p file)
                     (remhash file hax/org-goto-repository-cache)))
                 hax/org-goto-repository-cache)

        ;; Collect entries from all org files using append instead of nconc
        (dolist (file org-files)
          (when (file-readable-p file)
            (setq entries (append entries (hax/get-org-headings-cached file project-root)))))

        (ivy-read "Goto: " entries
                  :history 'counsel-org-goto-history
                  :action #'counsel-org-goto-action
                  :caller 'hax/counsel-org-goto-repository))
    (message "Not in a projectile project")))

(defun hax/clear-org-goto-repository-cache ()
  "Clear the org goto repository cache."
  (interactive)
  (clrhash hax/org-goto-repository-cache)
  (message "Org goto repository cache cleared"))

(map! :leader
      :desc "Goto org heading (repository)" "s o" #'hax/counsel-org-goto-repository
      :desc "Clear org goto cache" "s O" #'hax/clear-org-goto-repository-cache)

(defun advice-remove-all (sym)
  "AUTOMATICALLY remove all advice from a function symbol, without
having to go through repeated invocations of the same function
over and over as suggested in the
https://lists.gnu.org/archive/html/emacs-devel/2017-04/msg00767.html (the
use case is 'I want to automate the logic and this is a basic
function for cleaning up in case the 'smart' advice system shits
itself once again')"
  (interactive "aFunction symbol: ")
  (advice-mapc (lambda (advice _props) (advice-remove sym advice)) sym))

