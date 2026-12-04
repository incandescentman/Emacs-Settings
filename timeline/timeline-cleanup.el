;;; timeline-cleanup.el --- Cleanup and cancel helpers for timeline -*- lexical-binding: t; -*-

;;; Commentary:
;; Automatic cleanup of empty diary stubs and interactive cancel commands.

;;; Code:

(require 'timeline-core)
(require 'timeline-calendar)
(require 'timeline-diary)

(defconst my-timeline--date-line-regexp "^[0-9]+/[0-9]+/[0-9]+$")
(defconst my-timeline--block-boundary-regexp
  (concat my-timeline--date-line-regexp "\\|^#")
  "Date line or diary comment, where the agenda reader ends an entry.")

(defun my-timeline--scan-date-body (&optional normalize)
  "From a date line, move to the next boundary and return t for a populated date.
When NORMALIZE is non-nil, give unbulleted notes the diary's bullet prefix."
  (forward-line 1)
  (let (populated)
    (while (and (not (eobp)) (not (looking-at-p my-timeline--block-boundary-regexp)))
      (unless (looking-at-p "^[ \t]*\\(?:-[ \t]*\\)?$")
        (setq populated t)
        (when (and normalize (not (looking-at-p "^  - ")))
          ;; The agenda also accepts a two-space bullet without a following space.
          (looking-at "^\\(?:  -[ \t]*\\|[ \t]*\\(?:-[ \t]+\\)?\\)")
          (replace-match "  - " t t)))
      (forward-line 1))
    populated))

(defun my-timeline--cleanup-empty-entries ()
  "Normalize note bullets and remove empty date stubs before saving the diary."
  (when (and buffer-file-name
             (string= (expand-file-name buffer-file-name)
                      (expand-file-name diary-file)))
    (save-excursion
      (save-restriction
        (widen)
        (goto-char (point-min))
        (while (re-search-forward my-timeline--date-line-regexp nil t)
          (let ((start (match-beginning 0))
                (date (match-string-no-properties 0)))
            (unless (or (my-timeline--scan-date-body t)
                        my-timeline--suspend-cleanup
                        (equal date my-timeline--cleanup-skip-date))
              (delete-region start (point)))))))))

(add-hook 'before-save-hook #'my-timeline--cleanup-empty-entries)

(defun my-calendar-cancel-current-entry ()
  "Delete the current empty date, or ask before deleting a populated date."
  (interactive)
  (unless (and buffer-file-name
               (string= (expand-file-name buffer-file-name)
                        (expand-file-name diary-file)))
    (user-error "Not in the diary file"))
  (save-excursion
    (save-restriction
      (widen)
      (beginning-of-line)
      (unless (looking-at-p my-timeline--block-boundary-regexp)
        (re-search-backward my-timeline--block-boundary-regexp nil t))
      (unless (looking-at-p my-timeline--date-line-regexp)
        (user-error "Not on a date entry"))
      (let* ((start (point))
             (populated (my-timeline--scan-date-body))
             (overlay (make-overlay start (point))))
        (overlay-put overlay 'face '(:background "lemonchiffon"))
        (run-at-time 0.5 nil #'delete-overlay overlay)
        (when (or (not populated)
                  (yes-or-no-p "Date entry is not empty. Delete anyway? "))
          (delete-region start (point))
          (message "Deleted %s date block." (if populated "non-empty" "empty"))
          (when (fboundp 'my-diary-return-to-calendar)
            (run-at-time 0.1 nil #'my-diary-return-to-calendar)))))))

;; Diary keys now belong to my-diary-mode; also retire the hook on reload.
(remove-hook 'markdown-mode-hook #'my-calendar--setup-cancel-shortcut)

(provide 'timeline-cleanup)

;;; timeline-cleanup.el ends here
