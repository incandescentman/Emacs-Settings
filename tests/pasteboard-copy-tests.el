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
      (cl-letf (((symbol-function 'shell-command-on-region)
                 (lambda (beg end _command &rest _)
                   (setq copied (buffer-substring-no-properties beg end)))))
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
      (cl-letf (((symbol-function 'gui-select-text)
                 (lambda (text) (setq copied text))))
        (pasteboard-copy-adaptive))
      (should (equal copied "Before -- after")))))

(ert-deftest pasteboard-copy-without-shared-detector-falls-back-to-verbatim ()
  (with-temp-buffer
    (org-mode)
    (insert "[[https://example.org/a--b][before -- after]]")
    (cl-letf (((symbol-function 'jay/period-in-link-target-p) nil))
      (should (equal (pasteboard--copy-with-prose-em-dashes (point-min) (point-max))
                     (buffer-string))))))

;;; pasteboard-copy-tests.el ends here
