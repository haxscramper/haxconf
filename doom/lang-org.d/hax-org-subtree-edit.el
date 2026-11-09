;;; -*- lexical-binding: t; -*-

(defun hax/org-after-todo-change-hook ()
  "Execute after TODO change state in the org-mode tree"
  (interactive)
  (when (org-is-completed-state org-state)
    (save-excursion
      (org-back-to-heading)
      (let* ((tree (org-element-at-point))
             (old (org-entry-get nil "TIMESTAMP")))
        (when old
          ;; Search for active timestamp range
          (search-forward "TIMESTAMP")
          (if (search-forward "<")
              (org-toggle-timestamp-or-range-type)))))))

(add-hook 'org-after-todo-state-change-hook #'hax/org-after-todo-change-hook)


(defun hax/org-add-log-entry (text &optional drawer prompt-for-note)
  "Insert TEXT as a log entry for the current Org heading.

If DRAWER is non-nil, log into that drawer name (default: \"LOGBOOK\").
When PROMPT-FOR-NOTE is non-nil, prompt for a note and insert it as an
indented continuation of the entry."
  (hax/log "Add log entry '%s' in '%s' with note '%s'" text drawer prompt-for-note)
  (let* ((org-log-into-drawer (or drawer "LOGBOOK"))
         (text (substring-no-properties (or text "")))
         (text (replace-regexp-in-string "\n\\'" "" text))
         (note
          (when prompt-for-note
            (substring-no-properties
             (read-string "Note: ")))))
    (org-with-wide-buffer
     (org-back-to-heading t)
     (save-excursion
       (let* ((pos (org-log-beginning t))
              (drawer-indent
               (save-excursion
                 (goto-char pos)
                 (current-indentation)))
              (entry-prefix (make-string drawer-indent ?\s))
              (note-prefix (make-string (+ drawer-indent 2) ?\s)))
         (goto-char pos)
         (unless (bolp)
           (insert "\n"))
         (dolist (line (split-string text "\n"))
           (insert entry-prefix line "\n"))
         (unless (string-empty-p (or note ""))
           (dolist (line (split-string note "\n"))
             (insert note-prefix line "\n"))))))))

(defun hax/org-rename-subtree (new-title)
  "Rename current Org subtree heading to NEW-TITLE and log the rename.

Adds a LOGBOOK entry:
  - Renamed on <rename date> from \"<original title>\""
  (interactive
   (progn
     (unless (derived-mode-p 'org-mode)
       (user-error "Not in org-mode"))
     (org-back-to-heading t)
     (let ((old (substring-no-properties (org-get-heading t t t t))))
       (list (read-string (format "Rename \"%s\" to: " old) old)))))

  (org-with-wide-buffer
   (org-back-to-heading t)
   (let* ((old-title (substring-no-properties (org-get-heading t t t t)))
          ;; `org-time-stamp-format' already includes <...> (or [...] if inactive),
          ;; so do NOT wrap it in extra <>.
          (ts (format-time-string (org-time-stamp-format t t) (current-time))))
     (org-edit-headline new-title)
     (hax/org-add-log-entry
      (format "- Renamed on %s from %S" ts old-title) ; %S gives "...", escaped
      "LOGBOOK")
     new-title)))


(defun hax/relative-hour-fraction (tdiff)
  (/ (if (< 0 tdiff)
         (mod (/ tdiff 60) 60)
       (- 60 (mod (/ tdiff 60) 60))) 60))

(defun hax/maybe-relative-time ()
  "Insert relative time (in hours) between current time and target
  subtree deadline/sheduled/timestamp if any."
  (save-excursion
    ;; (with-no-warnings (defvar date) (defvar entry))
    ;; (hax/log "%s" (calendar-absolute-from-gregorian date))

    (if (org-current-level)
        (let* ((time (org-entry-get nil "TIMESTAMP"))
               (dead (org-entry-get nil "DEADLINE"))
               (shed (org-entry-get nil "SCHEDULED")))
          (if (or time dead shed)
              ;; TODO Ensure prioritization of the deadline/sheduled time
              ;; happens properly.
              (let* ((parsed (ts-parse-org (or dead shed time)))
                     (time-diff (ts-difference parsed (ts-now))))
                (if (< -99 (/ time-diff 3600))
                    (format "%03d%s"
                            (/ time-diff 3600)
                            (hax/closest-unicode-fraction
                             (hax/relative-hour-fraction time-diff)))
                  "    "))
            "    "))
      "    ")))


(defun hax/org-prevent-same-state-change (func arg &optional _start)
  "Prevent state changes that don't actually change the state.
This function is meant to be used as advice before `org-todo'.
If the state to change to (ARG) is the same as the current state,
use `:override' advice to do nothing and prevent `org-todo' from
being called."

  (let ((current-state (remove-string-properties (org-get-todo-state))))
    (if (string-equal current-state arg)
        (hax/log "State is already \"%s\"" current-state)
      ;; (hax/log "Override transitioning states %s -> %s" current-state arg)
      (cl-return-from org-todo))))

;; (advice-add 'org-todo :around #'hax/org-prevent-same-state-change)

(setq hax/org-priority-list '(?X ?S ?A ?B ?C ?D ?E ?F))

(defun hax/org-priority-set-p ()
  (interactive)
  (let* ((element (org-element-context))
         (type (org-element-type element)))
    (if (eq type 'headline) (org-element-property :priority element)
      nil)))


(defun hax/org-change-priority (direction)
  (interactive)
  (let* ((cur-str (org-entry-get (point) "PRIORITY"))
         (cur (string-to-char cur-str))
         (new (char-to-string
               (if (eq direction 'up)
                   (or (nth 1 (member cur (reverse hax/org-priority-list)))
                       org-priority-lowest)
                 (or (nth 1 (member cur hax/org-priority-list))
                     org-priority-highest)))))
    (if (hax/org-priority-set-p)
        (if (or (and (eq direction 'down) (equal cur ?F))
                (and (eq direction 'up) (equal cur ?X)))
            (progn
              (hax/org-remove-priority-at-point)
              (hax/org-add-log-entry
               (format "- Priority \"%s\" Removed at %s"
                       cur-str (hax/current-timestamp))))
          (progn
            (org-entry-put (point) "PRIORITY" new)
            (hax/org-add-log-entry
             (format "- Priority \"%s\" Changed From \"%s\" at %s"
                     new cur-str (hax/current-timestamp)))))
      (progn
        (org-entry-put (point) "PRIORITY" cur-str)
        (hax/org-add-log-entry
         (format "- Priority \"%s\" Added at %s" cur-str (hax/current-timestamp)))))))

(defun hax/org-remove-priority-at-point ()
  (interactive)
  (let* ((element (org-element-at-point))
         (priority (org-element-property :priority element)))
    (when priority  ;; Only operate on headlines with a priority
      (save-excursion
        (goto-char (org-element-property :begin element))
        (re-search-forward "\\[#.\\]\s?" (org-element-property :end element))
        (replace-match "")))))

(require 'org)
(require 'hydra)


(defun hax/org-set-priority (priority)
  "Set or remove the current heading's PRIORITY and log the change."
  (save-excursion
    (org-back-to-heading t)
    ;; Allow every character in the custom priority list.
    (let* ((org-priority-highest (apply #'min hax/org-priority-list))
           (org-priority-lowest (apply #'max hax/org-priority-list))
           (old (org-element-property :priority (org-element-at-point)))
           (message
            (cond
             ((eq priority 'remove)
              (when old
                (format "- Priority \"%c\" Removed" old)))
             ((null old)
              (format "- Priority \"%c\" Added" priority))
             ((not (equal old priority))
              (format "- Priority \"%c\" Changed From \"%c\""
                      priority old)))))
      (when message
        (org-priority priority)
        (hax/org-add-log-entry
         (format "%s at %s" message (hax/current-timestamp)))))))

(eval
 `(defhydra hax/hydra-org-priority (:color blue :columns 4)
    "Priority"
    ,@(mapcar
       (lambda (priority)
         (list
          (downcase (char-to-string priority))
          `(hax/org-set-priority ,priority)
          (propertize
           (format "[#%c]" priority)
           'face (or (cdr (assq priority org-priority-faces))
                     'org-priority))))
       hax/org-priority-list)
    ("r" (hax/org-set-priority 'remove) "Remove")
    ("q" nil "Cancel")))

(defun org-count-subheadings ()
  "Count the number of direct and recursive subheadings below the current heading. Return cons with `(CHILDREN . DESCENDANTS)'"
  (interactive)
  (let ((descendants 0)
        (children 0)
        (heading-level (1+ (org-outline-level)))
        (end (save-excursion
               (ignore-errors
                 (outline-end-of-subtree)
                 (point)))))
    (when end
      (save-excursion
        (while (and (outline-next-heading)
                    (< (point) end))
          (progn
            (setf descendants (1+ descendants))
            (when (= heading-level (org-outline-level))
              (setf children (1+ children)))))))
    (cons children descendants)))

(defun hax/org-has-subtree () (< 0 (car (org-count-subheadings))))

(defun hax/compare-subtrees (t1 t2)
  (let* ((todo1 (car t1))
         (todo2 (car t2))
         (head1 (cdr t1))
         (head2 (cdr t2))
         (names (hax/org-todo-only-names))
         (res (if (and todo1 todo2) (> (-elem-index todo1 names)
                                       (-elem-index todo2 names))
                (if todo1 t
                  (if todo2 t
                    (string< head1 head2))))))
    ;; (hax/log ">> %s ? %s = %s" t1 t2 res)
    res))

(defun hax/getkey-title ()
  (cons (org-get-todo-state) (org-get-heading)))

(defun hax/sort-subtree-contextually ()
  (interactive)
  (if (hax/org-has-subtree)
      (progn
        (org-sort-entries nil ?F #'hax/getkey-title #'hax/compare-subtrees)
        (save-excursion
          (org-back-to-heading)
          (org-cycle-internal-local)
          (org-cycle-internal-local)))
    (save-excursion
      (outline-up-heading 1)
      (org-sort-entries nil ?f #'hax/getkey-title #'hax/compare-subtrees)
      (org-back-to-heading)
      (org-cycle-internal-local)
      (org-cycle-internal-local))))


(defun hax/org-insert-subtree-comment ()
  (interactive)
  (insert (format "%s COMMENT" (s-repeat (+ 1 (org-current-level)) "*")))
  (org-expiry-insert-created))


(cl-defun hax/org-insert-subtree-offset
    (level-offset &optional insert-above)
  (let* ((current-level
          (or (org-current-level)
              (save-excursion
                (when (org-back-to-heading t)
                  (org-current-level)))
              0))
         (target-level
          (hax/clamp (+ current-level level-offset) 1 nil))
         (target-buffer (current-buffer))
         (target-position
          (save-excursion
            (if insert-above
                (when (org-back-to-heading t)
                  (beginning-of-line))
              (when (org-back-to-heading t)
                (org-end-of-subtree t))
              (end-of-line))
            (point)))
         (line-is-empty
          (save-excursion
            (goto-char target-position)
            (= (line-beginning-position) (line-end-position))))
         (target-marker
          (copy-marker target-position))
         (template
          (concat
           (unless (or insert-above line-is-empty) "\n")
           (s-repeat target-level "*")
           " %?
  :PROPERTIES:
  :CREATED: %U
  :END:
"))
         (org-capture-templates
          `(("h" "Insert subtree"
             plain
             (function
              ,(lambda ()
                 (set-buffer target-buffer)
                 (goto-char target-marker)))
             ,template
             :empty-lines-before 0
             :empty-lines-after 0))))
    (org-capture nil "h")))

(defun hax/org-insert-subtree-same ()
  (interactive)
  (hax/org-insert-subtree-offset 0))

(defun hax/org-insert-subtree-below ()
  (interactive)
  (hax/org-insert-subtree-offset 1))

(defun hax/org-insert-subtree-above ()
  (interactive)
  (hax/org-insert-subtree-offset -1))

(cl-defun hax/org-insert-subtree-old-archive (&optional only-archives)
  (interactive)
  (hax/org-select-subtree-callback
   "Target subtree: "
   (lambda (x) (org-entry-put
                (point)
                "ARCHIVE_OLPATH_PARENT_ID"
                (hax/get-subtree-id-for-marker (cdr x))))
   'hax/org-insert-link-to-heading
   (org-collect-known-entries (org-get-known-file-buffers-archival only-archives))))

(defun hax/org-insert-todo-entry ()
  "Insert new TODO entry with creation date filled in. Simplified
down version of the `+org/insert-item-below' that does not do
anything context-aware. It simply inserts new 'TODO' entry after
the current one."
  (interactive)
  (org-end-of-subtree)
  (setq org-adapt-indentation t)
  (insert "\n\n" (make-string (or (org-current-level) 1) ?*) " TODO ")
  (setq org-expiry-inactive-timestamps t)
  (org-expiry-insert-created)
  (evil-insert-state)
  (hax/org-update-all-cookies)
  (hax/ensure-todo "TODO"))

(defun hax/org-sort-entries-recursive-multi (&optional keys)
  "Call `hax/org-sort-entries-recursive'.
If KEYS, call it for each of them; otherwise call interactively
until \\[keyboard-quit] is pressed."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (when (not (org-at-heading-p)) (outline-next-heading))
    (while (org-at-heading-p)
      (hax/dbg/looking-around)
      (when (hax/org-subtree-has-children) (org-sort-entries nil ?o))
      (outline-next-heading))))

(defun hax/org-add-id-to-all-subtrees ()
  "Ensure all subtrees have IDs"
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (when (not (org-at-heading-p)) (outline-next-heading))
    (while (org-at-heading-p)
      (org-id-get-create)
      (outline-next-heading))))

(defun hax/org-edit-id ()
  (interactive)
  (let* ((used (org-entry-get nil "ID"))
         (original (if used used "")))
    (org-entry-put nil "ID" (read-from-minibuffer ":ID:> " original))))

(defun hax/org-todo-only-names ()
  (--map (substring it 0 (s-index-of "(" it)) (car org-todo-keywords)))

(defun hax/insert-created-timestamp()
  "Insert a CREATED property using org-expiry.el for TODO entries"
  (interactive)
  (org-expiry-insert-created)
  (org-back-to-heading)
  (org-end-of-line)
  (insert " "))

