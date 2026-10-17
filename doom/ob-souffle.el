;;; ob-souffle.el --- Evaluate Soufflé blocks -*- lexical-binding: t; -*-

;;; Code:

(require 'ob)
(require 'subr-x)

(defvar org-babel-default-header-args:souffle
  '((:results . "output verbatim")
    (:exports . "both"))
  "Default header arguments for Soufflé source blocks.")

(defun org-babel-execute:souffle (body _params)
  "Execute Soufflé BODY and return its output.

Relations must have .output directives to appear in the results.
Input facts are read relative to the block's working directory.

Babel variable substitution is not implemented."
  (let ((source (make-temp-file "ob-souffle-" nil ".dl")))
    (unwind-protect
        (progn
          (with-temp-file source
            (insert body))
          (with-temp-buffer
            (let ((status
                   (process-file
                    "souffle" nil (list (current-buffer) t) nil
                    "-F" (expand-file-name default-directory)
                    "-D" "-"
                    source)))
              (unless (equal status 0)
                (error "Soufflé failed (%s):\n%s"
                       status
                       (string-trim-right (buffer-string))))
              (buffer-string))))
      (delete-file source))))

(provide 'ob-souffle)

;;; ob-souffle.el ends here
