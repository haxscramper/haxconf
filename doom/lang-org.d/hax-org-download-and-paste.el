;;; -*- lexical-binding: t; -*-

(defun hax/org-download-setup ()
  (interactive)
  ;; NOTE function redefinition should happen after the hook.
  (defun org-download-insert-link (link filename)
    ;; HACK Setting `org-download-display-inline-images' to `nil' does not
    ;; work - I need to explicitly override function call with an empty
    ;; function. I also need to remove all advices that were put on this
    ;; symbol to prevent `+org' hook from triggering.
    (let* ((beg (point))
           (line-beg (line-beginning-position))
           str)
      (insert
       (format "[[file:%s][image]]"
               (org-link-escape
                (funcall org-download-abbreviate-filename-function filename))))
      (setq str (buffer-substring-no-properties line-beg (point)))
      str))

  (advice-remove-all 'org-download-insert-link)

  (let ((base
         (if (buffer-file-name) (buffer-file-name)
           (let ((buf (org-capture-get :buffer)))
             (if buf (buffer-file-name buf)) (f-join hax/indexed.d "images")))))
    (setq org-download-image-dir
          (f-join (f-dirname base) (concat (f-base base) ".images")))
    (setq org-download-timestamp (concat (f-filename base) "_%Y%m%d-%H%M%S_" ))
    (setq org-image-actual-width 300)
    ;; Update configuration to it's original values - some doom emacs
    ;; configuration changes these as well, and I don't need it.
    (setq org-download-link-format-function
          #'org-download-link-format-function-default)
    ;; Don't redisplay all images in file on each insertion - if I need to
    ;; redisplay them, I can do it perfectly well by myself.
    (setq org-download-display-inline-images nil)
    (setq org-download-abbreviate-filename-function #'file-relative-name)
    (setq org-download-method 'directory)
    (setq org-download-heading-lvl nil)))



(defun hax/org-paste-clipboard (&optional default-name to-monochrome-image)
  (interactive "P")
  (require 'org-download)
  (require 'cl-lib)
  (let* ((file
          (when default-name
            (read-string
             (format "Filename [%s]: " org-download-screenshot-basename)
             nil nil org-download-screenshot-basename)))
         (targets
          (s-split
           "\n"
           (with-output-to-string
             (call-process
              "xclip" nil standard-output nil
              "-o" "-selection" "clipboard" "-t" "TARGETS"))))
         (image-target
          (or (and (member "image/png" targets) "image/png")
              (--first (s-starts-with? "image/" it) targets))))
    (if image-target
        (let* ((temp-dir (make-temp-file "org-download-" t))
               (source (expand-file-name "clipboard" temp-dir))
               (png (expand-file-name "image.png" temp-dir))
               (jpg (expand-file-name "image.jpg" temp-dir)))
          (unwind-protect
              (cl-labels
                  ((run (program destination &rest args)
                     (let ((status
                            (apply #'call-process
                                   program nil destination nil args)))
                       (unless (equal status 0)
                         (error "%s failed: %s" program status)))))
                ;; Preserve the clipboard bytes without text conversion.
                (let ((coding-system-for-read 'binary)
                      (coding-system-for-write 'binary))
                  (with-temp-file source
                    (set-buffer-multibyte nil)
                    (run "xclip" t
                         "-selection" "clipboard"
                         "-t" image-target "-o")))

                ;; Keep the original PNG unless conversion is requested.
                (if (and (equal image-target "image/png")
                         (not to-monochrome-image))
                    (copy-file source png)
                  (apply #'run "magick" nil source
                         (append
                          (when to-monochrome-image
                            '("-background" "white"
                              "-alpha" "remove" "-alpha" "off"
                              "-monochrome"))
                          (list png))))
                ;; If clipboard does not contain image use regular pasting logic,
                ;; otherwise insert image. Mapybe `p' should work differently in
                ;; org-mode instead, but I'm not sure about that.
                (run "magick" nil png
                     "-background" "white"
                     "-alpha" "remove" "-alpha" "off"
                     "-quality" "90"
                     jpg)

                (let* ((selected
                        (if (< (file-attribute-size (file-attributes jpg))
                               (file-attribute-size (file-attributes png)))
                            jpg
                          png))
                       (org-download-screenshot-file
                        (expand-file-name
                         (concat "screenshot."
                                 (file-name-extension selected))
                         temp-dir))
                       (org-download-screenshot-method
                        (format "cp -- %s %%s"
                                (shell-quote-argument selected))))
                  (org-download-screenshot file)))
            (delete-directory temp-dir t)))
      (evil-paste-after-without-register 1))))
