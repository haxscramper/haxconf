;;; -*- lexical-binding: t; -*-

(require 'org)
(require 'org-element)
(require 'org-clock)
(require 'org-ql)
(require 'json)
(require 'cl-lib)

(defun hax/org-time-to-iso-8601 (time)
  (when time
    (format-time-string "%Y-%m-%dT%H:%M:%S%z" time)))

(defun hax/org--timestamp-repeat (time-string)
  (when (and time-string
             (string-match "\\s-+\\([.+]?\\+[0-9]+[hdwmy]\\)" time-string))
    (match-string 1 time-string)))

(defun hax/org-timestamp-string-to-plist (time-string)
  (when time-string
    (list
     :timestamp (hax/org-time-to-iso-8601 (org-time-string-to-time time-string))
     :repeat (hax/org--timestamp-repeat time-string))))

(defun hax/org-entry-timestamp-plist (marker property)
  (org-with-point-at marker
    (hax/org-timestamp-string-to-plist (org-entry-get nil property))))

(defun hax/org-element--headline-path (headline)
  (let ((path nil)
        (node headline))
    (while node
      (when (eq (org-element-type node) 'headline)
        (push
         (substring-no-properties
          (or (org-element-property :raw-value node) ""))
         path))
      (setq node (org-element-property :parent node)))
    (cdr path)))

(defun hax/org-element--clock-end-time (clock)
  (let ((clock-text
         (buffer-substring-no-properties
          (org-element-property :begin clock)
          (org-element-property :end clock))))
    (when (string-match "--\\(\\[[^]]+\\]\\|<[^>]+>\\)" clock-text)
      (org-time-string-to-time (match-string 1 clock-text)))))

(defun hax/org-subtree-print-timestamps-iso8601 ()
  (interactive)
  (save-excursion
    (org-back-to-heading t)
    (save-restriction
      (org-narrow-to-subtree)
      (goto-char (point-min))
      (let ((ts-re (concat
                    org-ts-regexp-both
                    "\\|"
                    org-element--timestamp-regexp))
            times)
        (while (re-search-forward ts-re nil t)
          (let* ((raw (match-string-no-properties 0))
                 (time (org-time-string-to-time raw)))
            (push time times)))
        (when times
          (let* ((sorted (sort times #'time-less-p))
                 (last-time (car (last sorted))))
            last-time))))))


(defun hax/org-element--latest-clock-end-value (_headline marker)
  "Return the latest clock-in time for MARKER's task, or nil.
Ignore clocks belonging to child headings."
  (org-with-point-at marker
    (save-excursion
      (save-restriction
        (org-back-to-heading t)
        (let* ((begin (point))
               (end (save-excursion
                      (outline-next-heading)
                      (point)))
               latest)
          (narrow-to-region begin end)
          (org-element-map (org-element-parse-buffer) 'clock
            (lambda (clock)
              (let* ((timestamp (org-element-property :value clock))
                     (start (and timestamp
                                 (org-timestamp-to-time timestamp))))
                (when (and start
                           (or (null latest)
                               (time-less-p latest start)))
                  (setq latest start)))))
          latest)))))

(defun hax/org-diary-expr-to-plist (expr &optional literal)
  (cond
   ((numberp expr)
    (list :type "Number" :value expr))
   ((stringp expr)
    (list :type "String" :value (substring-no-properties expr)))
   ((null expr)
    (list :type "List" :args []))
   ((symbolp expr)
    (list :type "Symbol" :value (symbol-name expr)))
   ((consp expr)
    (unless (proper-list-p expr)
      (error "Cannot serialize diary expression %S: dotted lists are unsupported"
             expr))
    (cond
     ((and (not literal)
           (eq (car expr) 'quote)
           (= (length expr) 2)
           (listp (cadr expr)))
      (hax/org-diary-expr-to-plist (cadr expr) t))
     ((and (not literal) (symbolp (car expr)))
      (list
       :type "Call"
       :value (symbol-name (car expr))
       :args (vconcat
              (mapcar #'hax/org-diary-expr-to-plist (cdr expr)))))
     (t
      (list
       :type "List"
       :args (vconcat
              (mapcar
               (lambda (item)
                 (hax/org-diary-expr-to-plist item literal))
               expr))))))
   (t
    (error "Cannot serialize diary expression %S: unsupported Lisp value type %S"
           expr (type-of expr)))))

(defun hax/org-entry-diary-timestamps (marker)
  (org-with-point-at marker
    (save-excursion
      (save-restriction
        (org-back-to-heading t)
        (org-narrow-to-subtree)
        (forward-line 1)
        (let ((pattern "\\(?:\\([<[]\\)%%\\|^[ \t]*%%\\)\\((\\)")
              entries)
          (while (re-search-forward pattern nil t)
            (let ((opening (match-string-no-properties 1))
                  (begin (match-beginning 0))
                  (expression-begin (match-beginning 2)))
              (goto-char expression-begin)
              (let* ((read-circle nil)
                     (expr (read (current-buffer)))
                     (closing (cond
                               ((equal opening "<") ?\>)
                               ((equal opening "[") ?\]))))
                (when closing
                  (unless (eq (char-after) closing)
                    (error
                     "Invalid diary timestamp at %s:%d: expected %c after the S-expression"
                     (or (buffer-file-name) (buffer-name))
                     (line-number-at-pos begin t)
                     closing))
                  (forward-char 1))
                (push
                 (list
                  :active (if (equal opening "[") :json-false t)
                  :Expr (hax/org-diary-expr-to-plist expr))
                 entries))))
          (vconcat (nreverse entries)))))))

(defun hax/org-element-entry-plist (headline)
  (let* ((marker (org-element-property :org-marker headline))
         (priority-value (org-element-property :priority headline)))
    (list
     :title (substring-no-properties
             (or (org-element-property :raw-value headline) ""))
     :effort (org-with-point-at marker (org-entry-get nil "EFFORT"))
     :diary-timestamps (hax/org-entry-diary-timestamps marker)
     :created (hax/org-entry-timestamp-plist marker "CREATED")
     :deadline (hax/org-entry-timestamp-plist marker "DEADLINE")
     :scheduled (hax/org-entry-timestamp-plist marker "SCHEDULED")
     :last-repeat (hax/org-entry-timestamp-plist marker "LAST_REPEAT")
     :last-clocked-in (hax/org-time-to-iso-8601
                       (hax/org-element--latest-clock-end-value headline marker))
     :overall-time (org-with-point-at marker
                     (org-clock-sum-current-item))
     :todo-state (when-let ((todo (org-element-property :todo-keyword headline)))
                   (substring-no-properties todo))
     :subtree-priority (when priority-value
                         (char-to-string priority-value))
     :subtree-tags (mapcar #'substring-no-properties
                           (org-element-property :tags headline))
     :file (substring-no-properties
            (or (buffer-file-name (marker-buffer marker)) ""))
     :subtree-path (hax/org-element--headline-path headline)
     :subtree-line (org-with-point-at marker
                     (line-number-at-pos)))))

(defun hax/org-ql-collect-groups (groups)
  (mapcar
   (lambda (group)
     (let* ((header (plist-get group :header))
            (files (plist-get group :files))
            (query (plist-get group :query))
            (sort (plist-get group :sort))
            (entries
             (mapcar
              #'hax/org-element-entry-plist
              (org-ql-select files query
                :sort sort
                :action 'element-with-markers))))
       (list
        :header header
        :entries entries)))
   groups))

(defun hax/detail/configure-org-agenda-query ()
  (setq hax/org-ql-dashboard-groups
        ))

(defun hax/json-normalize (value)
  (cond
   ((null value)
    :null)
   ((eq value :json-false)
    :false)
   ((and (listp value)
         (keywordp (car value)))
    (let ((object (make-hash-table :test #'equal)))
      (cl-loop for (key val) on value by #'cddr
               do
               (puthash
                (substring (symbol-name key) 1)
                (hax/json-normalize val)
                object))
      object))
   ((or (listp value) (vectorp value))
    (vconcat (mapcar #'hax/json-normalize value)))
   (t
    value)))


(defun hax/get-agenda-json ()
  (json-serialize
   (hax/json-normalize
    (hax/org-ql-collect-groups
     `((:header "In progress (NEXT/WIP/PAUSED/BLOCKED)"
        :files ,(org-agenda-files)
        :query (and
                (not (todo "DONE" "CANCELED" "FAILED" "PARTIALLY"))
                (not (tags-local "agenda##no_collect"))
                (or
                 (tags-local "project##subproject")
                 (todo "NEXT" "WIP" "PAUSED" "BLOCKED"))))

       (:header "Staging todo"
        :files (,(expand-file-name hax/staging.org))
        :query (and (level 1) (todo "TODO")) (not (tags-local "agenda##no_collect")))

       (:header "Notes & High priority project todos"
        :files (,(expand-file-name hax/notes.org)
                ,(expand-file-name hax/projects.org))
        :query (and
                (todo "TODO")
                (not (tags-local "agenda##no_collect"))
                (or
                 (and (path ,(expand-file-name hax/notes.org)))
                 (and
                  (path ,(expand-file-name hax/projects.org))
                  (or (priority "X") (priority "A") (priority "S"))))))

       ;; (:header "2-week preview"
       ;;  :files ,(org-agenda-files)
       ;;  :query (and
       ;;          (not (todo "COMPLETED"))
       ;;          (not (todo "DONE"))
       ;;          (not (todo "CANCELLED"))
       ;;          (or
       ;;           (scheduled :from today :to 14)
       ;;           (deadline :from today :to 14)
       ;;           (ts :from today :to 14)) ))

       (:header "Repeated todos"
        :files (,(expand-file-name hax/repeated.org))
        :query (todo "TODO")))))))

(defun hax/rofi-select-agenda-subtree ()
  (interactive)
  (let* ((json-file "/tmp/hax-agenda-rofi.json")
         (json-object-type 'alist)
         (json-array-type 'list)
         (json-key-type 'string))
    (with-temp-buffer
      (insert (hax/get-agenda-json))
      (json-pretty-print-buffer)
      (write-region nil nil json-file nil 'silent))
    (let ((selected
           (string-trim-right
            (with-temp-buffer
              (call-process "hax_org_agenda.py" nil t nil json-file)
              (buffer-string)))))
      (hax/log "selected [%s]" selected)
      (unless (string-empty-p selected)
        (let* ((item (json-read-from-string selected))
               (file (alist-get "file" item nil nil #'string=))
               (line (alist-get "subtree-line" item nil nil #'string=)))
          (when (and file line)
            (find-file file)
            (goto-char (point-min))
            (forward-line (1- line))
            (org-show-context)
            (org-show-entry)
            (recenter)))))))

(when nil
  (write-to-file-unquoted "/tmp/hax-emacs.log" "")
  (let ((json-object-type 'alist)
        (json-array-type 'list)
        (json-key-type 'string))
    (with-temp-buffer
      (insert (hax/get-agenda-json))
      (json-pretty-print-buffer)
      (write-region nil nil "/tmp/result.json")))
  (hax/rofi-select-agenda-subtree))

