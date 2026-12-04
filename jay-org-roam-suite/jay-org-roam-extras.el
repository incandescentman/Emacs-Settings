;;; jay-org-roam-extras.el --- User-facing Org-roam extras  -*- lexical-binding: t; -*-

;;; Commentary:
;; Sidecar module for interactive Org-roam helpers that do not belong in the
;; suite's core/profile/template plumbing. This keeps the suite architecture
;; clean while moving user-facing commands out of `shared-functions.org'.

;;; Code:

(require 'dash)

(use-package org-roam-ui
  :defer t
  :after org-roam
  :config
  (setq org-roam-ui-sync-theme t
        org-roam-ui-follow t
        org-roam-ui-update-on-save t
        org-roam-ui-open-on-start t))

(defvar refile-or-roam-refile-mode nil)

(defconst jay/morning-pages-directory
  "/Users/jay/Dropbox/roam/morning-pages/"
  "Directory containing daily morning-pages notes.")

(defun morning-pages ()
  "Open or create today's Org-roam morning-pages note."
  (interactive)
  (require 'org-id)
  (require 'org-roam)
  (let* ((today (format-time-string "%Y-%m-%d"))
         (file (expand-file-name
                (format "morning-pages-%s.org" today)
                jay/morning-pages-directory))
         (new-file (not (file-exists-p file))))
    (make-directory jay/morning-pages-directory t)
    (find-file file)
    (when new-file
      (insert
       (format
        (concat ":PROPERTIES:\n"
                ":ID: %s\n"
                ":END:\n"
                "#+TITLE: Morning Pages — %s\n"
                "#+CREATED: [%s]\n"
                "#+FILETAGS: :morning-pages:\n\n"
                "- Links ::\n\n"
                "* %s\n\n"
                "** Morning Pages\n\n"
                ": Remember: Dictating is allowed for this, and is maybe often even sometimes better!\n\n")
        (let ((org-id-method 'ts)) (org-id-new))
        today
        (format-time-string "%Y-%m-%d %a %H:%M")
        (format-time-string "%A, %B %-d, %Y")))
      (save-buffer)
      (when (file-in-directory-p file org-roam-directory)
        (org-roam-db-update-file file)))))

(defun select-refile-mode ()
  (interactive)
  (setq refile-or-roam-refile-mode
        (completing-read
         "Would you like to refile this region or subtree to Org file or Org-roam file? (org-refile or org-roam-refile): "
         '("org-refile" "org-roam-refile"))))

(defun choose-refile-method-and-refile ()
  "Choose the refile method and refile the current subtree or region."
  (interactive)
  (unless refile-or-roam-refile-mode
    (select-refile-mode))
  (if (use-region-p)
      (save-excursion
        (if (string= refile-or-roam-refile-mode "org-refile")
            (progn
              (refile-region-or-subtree)
              (message "Refiled to Org file"))
          (progn
            (org-roam-refile-region-or-subtree)
            (message "Refiled to Org-roam file"))))
    (let ((current-heading (org-get-heading t t t t)))
      (save-excursion
        (if (string= refile-or-roam-refile-mode "org-refile")
            (progn
              (refile-region-or-subtree)
              (message "Refiled to Org file %s" current-heading))
          (progn
            (org-roam-refile-region-or-subtree)
            (message "Refiled to Org-roam file %s" current-heading)))))))

(defun org-roam-auto-link-buffer ()
  "Link unambiguous exact single-word node titles in Org prose.
Leave Org structure, existing links, and names shared by multiple nodes alone."
  (interactive)
  (require 'org)
  (require 'org-roam)
  (let ((titles (make-hash-table :test #'equal))
        (matches nil)
        (linked 0))
    (dolist (node (org-roam-node-list))
      (let ((title (org-roam-node-title node))
            (id (org-roam-node-id node)))
        (when (and id (stringp title)
                   (string-match-p "\\`\\w+\\'" title))
          (let ((prior (gethash title titles)))
            (puthash title
                     (cond ((null prior) id)
                           ((equal prior id) id)
                           (t :ambiguous))
                     titles)))))
    (save-excursion
      (goto-char (point-min))
      (let ((case-fold-search nil))
        (while (re-search-forward "\\b\\w+\\b" nil t)
          (let* ((beg (match-beginning 0))
                 (end (match-end 0))
                 (title (match-string-no-properties 0))
                 (id (gethash title titles)))
            (when (and (stringp id)
                       (save-excursion
                         (goto-char beg)
                         (eq (org-element-type (org-element-context))
                             'paragraph)))
              (push (list beg end id) matches)))))
      ;; Reverse buffer order keeps the remaining positions valid.
      (atomic-change-group
        (dolist (match matches)
          (pcase-let ((`(,beg ,end ,id) match))
            (let ((description (buffer-substring-no-properties beg end)))
              (delete-region beg end)
              (goto-char beg)
              (insert (org-link-make-string (concat "id:" id) description))
              (setq linked (1+ linked)))))))
    (when (called-interactively-p 'interactive)
      (message "Linked %d prose match%s" linked (if (= linked 1) "" "es")))
    linked))

(defun jay/org-roam--backlink-sources (node)
  "Return unique nodes that link to NODE."
  (mapcar #'org-roam-backlink-source-node
          (org-roam-backlinks-get node :unique t)))

(defun kb/find-node-backlink (arg &optional node choices)
  "Browse nodes through backlinks, then visit the selected node.
With prefix ARG, start from backlinks to the node at point.  Otherwise
start from all nodes.  After each selection, choose that node again to
visit it, or choose one of its backlinks to continue traversing.  NODE
and CHOICES provide a starting point for callers."
  (interactive "P")
  (require 'org-roam)
  (let* ((current (or node (and arg (org-roam-node-at-point t))))
         (candidates
          (or choices
              (if arg
                  (jay/org-roam--backlink-sources current)
                (org-roam-node-list)))))
    (catch 'jay/org-roam-visited
      (while t
        (let* ((ids (delete-dups
                     (delq nil (mapcar #'org-roam-node-id candidates))))
               (selected
                (progn
                  (unless ids
                    (user-error "No nodes available for this backlink step"))
                  (org-roam-node-read
                   nil (lambda (candidate)
                         (member (org-roam-node-id candidate) ids))
                   nil t "Node: "))))
          (unless (and selected
                       (member (org-roam-node-id selected) ids))
            (user-error "Choose an existing node from the list"))
          (if (and current
                   (equal (org-roam-node-id current)
                          (org-roam-node-id selected)))
              (throw 'jay/org-roam-visited (org-roam-node-visit selected))
            (setq current selected
                  candidates (cons selected
                                   (jay/org-roam--backlink-sources selected)))))))))

;; Ad-hoc parser diagnostics for Dropbox-synced Org trees.
;; These stay in the sidecar because they are interactive troubleshooting
;; tools, not core suite plumbing.
(defun jay/debug-scan-org-tree (root)
  "Recursively scan ROOT for *.org files that choke `org-element-parse-buffer'."
  (interactive "DDirectory to scan: ")
  (require 'org)
  (let ((bad nil)
        (total 0))
    (dolist (file (directory-files-recursively root "\\.org\\'"))
      (setq total (1+ total))
      (with-temp-buffer
        (insert-file-contents file nil nil nil 'replace)
        (condition-case err
            (org-element-parse-buffer)
          (error
           (push (cons file err) bad)))))
    (if bad
        (progn
          (message "❌  %d / %d Org files failed to parse:" (length bad) total)
          (dolist (p (reverse bad))
            (message "    %s  ---  %S" (car p) (cdr p))))
      (message "✅  All %d Org files parsed cleanly" total))
    bad))

(defun jay/debug-current-buffer ()
  "Parse the current Org buffer and echo success or first error."
  (interactive)
  (condition-case err
      (progn (org-element-parse-buffer) (message "✅ no parse errors"))
    (error (message "❌ %S" err))))

(defun jay/find-suspect-lines (&optional max-indent max-len)
  "Echo line numbers with very deep bullet indent or very long length."
  (interactive)
  (let* ((max-indent (or max-indent 40))
         (max-len (or max-len 800))
         (re-bullet "^[ \t]*[-+*]\\|^[ \t]*[0-9]+[.)]"))
    (save-excursion
      (goto-char (point-min))
      (while (not (eobp))
        (let* ((bol (point))
               (eol (line-end-position))
               (len (- eol bol))
               (indent (progn
                         (skip-chars-forward " \t")
                         (current-column))))
          (when (or (and (looking-at re-bullet) (>= indent max-indent))
                    (> len max-len))
            (message "⚠️  line %d: indent %d, length %d"
                     (line-number-at-pos) indent len)))
        (forward-line 1)))))

(provide 'jay-org-roam-extras)
;;; jay-org-roam-extras.el ends here
