;;; pasteboard-copy-tests.el --- Copy cleanup regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'org)

(defconst pasteboard-copy-test-root
  (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))

;; The full spacecraft module needs the normal Spacemacs package set. In a
;; standalone batch test, evaluate its real link predicate from the tangled
;; file so URL handling still has one implementation.
(with-temp-buffer
  (insert-file-contents (expand-file-name "spacecraft-mode.el" pasteboard-copy-test-root))
  (goto-char (point-min))
  (unless (re-search-forward "^(defun jay/period-in-link-target-p" nil t)
    (error "Missing jay/period-in-link-target-p"))
  (goto-char (match-beginning 0))
  (eval (read (current-buffer))))

(load (expand-file-name "pasteboard-copy-and-paste-functions.el" pasteboard-copy-test-root)
      nil t)

(ert-deftest pasteboard-copy-prose-dashes-preserve-literal-spans ()
  (dolist (spec
           '(("Before -- after and then --- done" . "Before — after and then — done")
             ("[[https://example.org/a--b][before -- after]]" .
              "[[https://example.org/a--b][before — after]]")
             ("https://example.org/a--b and foo--bar" .
              "https://example.org/a--b and foo—bar")
             ("See <https://example.org/a--b> -- now" .
              "See <https://example.org/a--b> — now")
             ("~foo--bar~ and =x---y= then -- done" .
              "~foo--bar~ and =x---y= then — done")
             ("src_sh{foo--bar} and prose -- here" .
              "src_sh{foo--bar} and prose — here")
             ("Use git diff --stat and --no-cache -- then go" .
              "Use git diff --stat and --no-cache — then go")
             ("#+begin_src sh\nfoo--bar --stat\n#+end_src\n\nMore --- prose" .
              "#+begin_src sh\nfoo--bar --stat\n#+end_src\n\nMore — prose")))
    (with-temp-buffer
      (org-mode)
      (insert (car spec))
      (should (equal (pasteboard--copy-with-prose-em-dashes (point-min) (point-max))
                     (cdr spec))))))

(ert-deftest pasteboard-copy-partial-selection-keeps-source-context ()
  (with-temp-buffer
    (org-mode)
    (insert "Before -- [[https://example.org/a--b][label -- text]] after --")
    (goto-char (point-min))
    (search-forward "a--b")
    (should (equal (pasteboard--copy-with-prose-em-dashes (- (point) 3) (1- (point)))
                   "--"))
    (goto-char (point-min))
    (search-forward "label -- text")
    (should (equal (pasteboard--copy-with-prose-em-dashes (- (point) 7) (- (point) 5))
                   "—"))))

(ert-deftest pasteboard-copy-adaptive-preserves-link-target-on-clipboard ()
  (with-temp-buffer
    (org-mode)
    (insert "[[https://example.org/a--b][before -- after]]")
    (goto-char (point-min))
    (set-mark (point-max))
    (let ((transient-mark-mode t)
          (mark-active t)
          copied)
      (cl-letf (((symbol-function 'call-process-region)
                 (lambda (text _end _program &rest _)
                   (setq copied text)
                   0)))
        (pasteboard-copy-adaptive))
      (should (equal copied "[[https://example.org/a--b][before — after]]")))))

(ert-deftest pasteboard-copy-adaptive-forced-verbatim-remains-verbatim ()
  (with-temp-buffer
    (org-mode)
    (insert "Before -- after")
    (goto-char (point-min))
    (set-mark (point-max))
    (let ((transient-mark-mode t)
          (mark-active t)
          (current-prefix-arg '(4))
          copied)
      (cl-letf (((symbol-function 'call-process-region)
                 (lambda (text _end _program &rest _)
                   (setq copied text)
                   0)))
        (pasteboard-copy-adaptive))
      (should (equal copied "Before -- after")))))

(ert-deftest pasteboard-copy-without-shared-detector-falls-back-to-verbatim ()
  (with-temp-buffer
    (org-mode)
    (insert "[[https://example.org/a--b][before -- after]]")
    (cl-letf (((symbol-function 'jay/period-in-link-target-p) nil))
      (should (equal (pasteboard--copy-with-prose-em-dashes (point-min) (point-max))
                     (buffer-string))))))

(ert-deftest pasteboard-copy-failure-keeps-cut-region ()
  (dolist (command '(pasteboard-cut pasteboard-cut-adaptive
                    pasteboard-cut-and-capitalize
                    pasteboard-cut-and-capitalize-and-replace-em-dashes))
    (with-temp-buffer
      (org-mode)
      (insert "Keep this writing")
      (goto-char (point-min))
      (set-mark (point-max))
      (let ((transient-mark-mode t)
            (mark-active t))
        (cl-letf (((symbol-function 'call-process-region)
                   (lambda (&rest _) 1)))
          (should-error (funcall command) :type 'user-error))
        (should (equal (buffer-string) "Keep this writing"))))))

(ert-deftest pasteboard-copy-failure-keeps-forced-cut-region ()
  (with-temp-buffer
    (org-mode)
    (insert "Keep this writing")
    (goto-char (point-min))
    (set-mark (point-max))
    (let ((transient-mark-mode t)
          (mark-active t)
          (current-prefix-arg '(4)))
      (cl-letf (((symbol-function 'call-process-region)
                 (lambda (&rest _) 1)))
        (should-error (pasteboard-cut-adaptive) :type 'user-error))
      (should (equal (buffer-string) "Keep this writing")))))

(ert-deftest pasteboard-copy-success-still-cuts-and-copies ()
  (with-temp-buffer
    (org-mode)
    (insert "Before -- after")
    (goto-char (point-min))
    (set-mark (point-max))
    (let ((transient-mark-mode t)
          (mark-active t)
          copied)
      (cl-letf (((symbol-function 'call-process-region)
                 (lambda (text _end _program &rest _)
                   (setq copied text)
                   0))
                ((symbol-function 'my/fix-space) #'ignore)
                ((symbol-function 'my/beginning-of-sentence-p) (lambda () nil)))
        (pasteboard-cut-adaptive))
      (should (equal copied "Before — after"))
      (should (equal (buffer-string) "")))))

(ert-deftest pasteboard-empty-or-unreadable-clipboard-is-rejected ()
  (dolist (status '(0 1))
    (cl-letf (((symbol-function 'call-process)
               (lambda (&rest _) status)))
      (should-error (pasteboard--clipboard-string) :type 'user-error)))
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _) (insert " \n") 0)))
    (should (equal (pasteboard--clipboard-string) " \n")))
  (cl-letf (((symbol-function 'call-process)
             (lambda (&rest _) (insert "one\r\ntwo\rthree\r") 0)))
    (should (equal (pasteboard--clipboard-string) "one\ntwo\nthree"))))

(ert-deftest pasteboard-empty-text-never-replaces-selection ()
  (dolist (command '((pasteboard-paste . explicit)
                     (pasteboard-paste-clean . explicit)
                     (pasteboard-paste-verbatim . explicit)
                     (pasteboard-paste-adaptive . clipboard)
                     (pasteboard-paste-adaptive . forced)))
    (with-temp-buffer
      (org-mode)
      (insert "Keep this writing")
      (goto-char (point-min))
      (set-mark (point-max))
      (let ((transient-mark-mode t)
            (mark-active t)
            (current-prefix-arg (and (eq (cdr command) 'forced) '(4))))
        (cl-letf (((symbol-function 'call-process)
                   (lambda (&rest _) 0)))
          (should-error (cond
                         ((eq (car command) 'pasteboard-paste-clean)
                          (pasteboard-paste-clean nil ""))
                         ((eq (cdr command) 'explicit)
                          (funcall (car command) ""))
                         (t (funcall (car command))))
                        :type 'user-error))
        (should (equal (buffer-string) "Keep this writing"))))))

(ert-deftest pasteboard-nonempty-whitespace-remains-pasteable ()
  (with-temp-buffer
    (org-mode)
    (insert "Replace me")
    (goto-char (point-min))
    (set-mark (point-max))
    (let ((transient-mark-mode t)
          (mark-active t))
      (cl-letf (((symbol-function 'my/fix-space) #'ignore))
        (pasteboard-paste-clean nil " \n"))
      (should (equal (buffer-string) " \n")))))

;;; pasteboard-copy-tests.el ends here
