;;; captain-typing-tests.el --- Org typing regressions -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl) ; The writing commands use the legacy cl functions.
(require 'org)
(require 'use-package)

(let ((root (expand-file-name ".." (file-name-directory load-file-name))))
  (dolist (file '("elpa-supplement/auto-capitalize.el" "org-authoring.el"
                  "spacecraft-mode.el" "smart-return.el" "keys.el"))
    (load (expand-file-name file root) nil t)))

(defun jay/test-type-with-captain (before keys &optional after)
  "Type KEYS between BEFORE and AFTER in an Org buffer with the diary bindings."
  (save-window-excursion
    (with-temp-buffer
      ;; Keyboard macros type into the selected window's buffer.
      (switch-to-buffer (current-buffer))
      (org-mode)
      (insert before)
      (save-excursion (when after (insert after)))
      (setq-local sentence-end-double-space nil)
      (abbrev-mode 1)
      (should (bound-and-true-p captain-mode))
      (should-not (bound-and-true-p auto-capitalize-mode))
      ;; Reproduce the global bindings underneath the Org overrides.
      (let ((global-map (copy-keymap global-map)))
        (define-key global-map "." #'insert-period)
        (define-key global-map ":" #'smart-colon)
        (execute-kbd-macro keys))
      (buffer-substring-no-properties (point-min) (point-max)))))

(ert-deftest jay/captain-finishes-word-with-smart-punctuation ()
  (dolist (ending '(" " "." "?" "!" "," ";" ":"))
    (ert-info ((format "First word finished by %S" ending))
      (should (equal (jay/test-type-with-captain "I asked. " (concat "why" ending))
                     (concat "I asked. Why" ending))))))

(ert-deftest jay/captain-leaves-the-following-word-alone ()
  (should (equal (jay/test-type-with-captain "I paused. " "maybe " "Tuesday.")
                 "I paused. Maybe Tuesday.")))

(ert-deftest jay/automatic-downcasing-respects-prose-spelling ()
  (require 'jinx)
  (let ((org-mode-hook (cons #'jinx-mode org-mode-hook))
        (jinx-languages "en_US")
        (before "And then after that"))
    (dolist (pair '(("Chinese intelligence seized the opportunity." . "Chinese intelligence seized the opportunity.")
                    ("Jensen" . "Jensen") ("Alice" . "Alice") ("Zalveth" . "Zalveth")
                    ("China" . "China") ("China’s" . "China’s") ("Bush" . "Bush")
                    ("Yale" . "Yale") ("Romeo" . "Romeo")
                    ("Then" . "then") ("It" . "it") ("Will" . "will")
                    ("August" . "August") ("March" . "March") ("May" . "May")
                    ("Fortune" . "Fortune") ("Fortune’s" . "Fortune’s")
                    ("Tuesday" . "Tuesday") ("CIA" . "CIA") ("iPhone" . "iPhone")
                    ("L.A." . "L.A.") ("D.C." . "D.C.") ("J. Smith" . "J. Smith")
                    ("I’m" . "I’m") ("She" . "she")))
      (dolist (key '("," ";"))
        (should (equal (jay/test-type-with-captain (concat before ".") key (concat " " (car pair)))
                       (concat before key " " (cdr pair)))))
      (with-temp-buffer
        (org-mode)
        (insert "start " (car pair))
        (goto-char (point-min))
        (capitalize-word 1)
        (should (equal (buffer-string) (concat "Start " (cdr pair)))))
      (with-temp-buffer
        (org-mode)
        (insert "I " (car pair))
        (goto-char 2)
        (downcase-save-excursion)
        (should (= (point) 2))
        (should (equal (buffer-string) (concat "I " (cdr pair))))))))

(ert-deftest jay/prose-separators-preserve-mid-sentence-capitals ()
  (require 'jinx)
  (let ((org-mode-hook (cons #'jinx-mode org-mode-hook))
        (jinx-languages "en_US"))
    (dolist (key '("," ";"))
      (dolist (pair '(("It is due Tuesday" . " March 3")
                      ("We met on Friday" . " August 8")
                      ("In his book" . " The Righteous Mind")
                      ("Oh" . " God") ("I knew that" . " Then he left")
                      ("I visited L.A." . " Then") ("For example, e.g." . " Then")))
        (should (equal (jay/test-type-with-captain (car pair) key (cdr pair))
                       (concat (car pair) key (cdr pair)))))
      (dolist (mark '("." "!" "?" "..." "…"))
        (dolist (word '("Then" "China" "Jensen"))
          (let* ((after (concat " " word))
                 (want (concat "I knew that" key (if (equal word "Then") " then" after))))
            (should (equal (jay/test-type-with-captain "I knew that" key (concat mark after)) want))
            (should (equal (jay/test-type-with-captain (concat "I knew that" mark) key after) want))
            (should (equal (jay/test-type-with-captain (concat "I knew that" mark " ") key word) want)))))
      (should (equal (jay/test-type-with-captain "He stopped." key " “Then”")
                     (concat "He stopped" key " “Then”")))
      (dolist (split '(("He said “Stop" ".” Then") ("He said “Stop." "” Then")
                       ("He said “Stop.”" " Then") ("He said “Stop.” " "Then")))
        (should (equal (jay/test-type-with-captain (car split) key (cadr split))
                       (if (equal key ",") "He said “Stop,” then" "He said “Stop”; then"))))
      (should (equal (jay/test-type-with-captain "We agreed (at last.)" key " Then")
                     (concat "We agreed (at last)" key " then"))))))

(ert-deftest jay/insert-punctuation-between-existing-digits ()
  (dolist (example '(("The rate is 3" "." "14 percent.")
                     ("We start at 10" ":" "30 tomorrow.")
                     ("About 1" "," "000 people came.")))
    (pcase-let ((`(,before ,key ,after) example))
      (should (equal (jay/test-type-with-captain before key after)
                     (concat before key after)))))
  (should (equal (jay/test-type-with-captain "We counted 3" "," " then left.")
                 "We counted 3, then left.")))

(ert-deftest jay/period-inside-address-or-org-target-is-literal ()
  (dolist (parts '(("Visit https://example" "com today.")
                   ("Visit www.example" "com today.")
                   ("Write to pat@example" "com today.")
                   ("Write to first" "last@example.com today.")
                   ("Visit https://example.com/a" ".b today.")
                   ("Open [[https://example" "com][the site]].")
                   ("Open [[file:My notes/report" "pdf][the draft]].")
                   ("Open <file:report" "pdf>.")
                   ("Open [[my" "section]].")))
    (should (equal (jay/test-type-with-captain (car parts) "." (cadr parts))
                   (concat (car parts) "." (cadr parts))))))

(ert-deftest jay/period-after-address-or-in-link-description-ends-sentence ()
  (dolist (before '("Visit https://example.com" "Email pat@example.com"
                    "Open [[https://example.com][the site]]"))
    (should (equal (jay/test-type-with-captain before "." " then leave.")
                   (concat before ". Then leave."))))
  (should (equal (jay/test-type-with-captain "See [[https://example.com][one" "." " then two]].")
                 "See [[https://example.com][one. Then two]].")))

(ert-deftest jay/typing-mixed-case-names-with-personal-abbrevs ()
  (let ((global-abbrev-table (make-abbrev-table)))
    (dolist (entry '(("iphone" "iPhone") ("ebay" "eBay") ("ios" "iOS") ("macos" "MacOS")))
      (apply #'define-abbrev global-abbrev-table entry))
    (dolist (name '("iPhone" "eBay" "iOS" "macOS" "NVIDIA" "McDonald"))
      (dolist (before '("He left. " "We used "))
        (should (equal (jay/test-type-with-captain before (concat name " sales rose."))
                       (concat before name " sales rose.")))))
    (should (equal (jay/test-type-with-captain "We used " "iphone ") "We used iPhone "))))

(ert-deftest jay/kill-first-word-preserves-case-of-new-sentence-start ()
  (dolist (name '("CIA" "iPhone"))
    (should (equal (jay/test-type-with-captain "He left. " (kbd "C-d") (concat "First " name " sales rose."))
                   (concat "He left. " name " sales rose."))))
  (should (equal (jay/test-type-with-captain "He left. " (kbd "C-d") "First sales rose.")
                 "He left. Sales rose.")))

(ert-deftest jay/sentence-punctuation-preserves-existing-capitals ()
  (require 'jinx)
  (let ((org-mode-hook (cons #'jinx-mode org-mode-hook))
        (jinx-languages "en_US"))
    (dolist (key '("." "?" "!"))
      (dolist (pair '(("CIA agents" . "CIA agents") ("KGB agents" . "KGB agents")
                      ("NVIDIA rose" . "NVIDIA rose") ("YouTube grew" . "YouTube grew")
                      ("McDonald spoke" . "McDonald spoke") ("iPhone sales" . "iPhone sales")
                      ("then Mark said" . "Then Mark said") ("then March came" . "Then March came")))
        (let ((expected (concat "He left" key " " (cdr pair))))
          (should (equal (jay/test-type-with-captain "He left" key (concat ", " (car pair)))
                         expected))
          (should (equal (jay/test-type-with-captain "He left," key (concat " " (car pair)))
                         expected)))))))

(ert-deftest jay/prose-punctuation-keeps-space-before-quoted-speech ()
  (dolist (key '("," ";" ":" "." "?" "!"))
    (dolist (quote '("‘Then’ he left." "“Then” he left." "\"Then\" he left."))
      (let ((expected (concat "He said" key " " quote)))
        (should (equal (jay/test-type-with-captain "He said" key (concat " " quote))
                       expected))
        (should (equal (jay/test-type-with-captain "He said " key quote)
                       expected))))))

(ert-deftest jay/automatic-downcasing-requires-a-dictionary ()
  (with-temp-buffer
    (insert "Jensen")
    (goto-char (point-min))
    (setq-local jinx--dicts nil)
    (jay/downcase-next-prose-word)
    (should (equal (buffer-string) "Jensen"))))

(ert-deftest jay/punctuation-without-jinx-word-check ()
  (let ((org-mode-hook (cons (lambda () (setq-local jinx--dicts '(test-dictionary)))
                             org-mode-hook)))
    (cl-letf (((symbol-function 'jinx--word-valid-p) nil))
      (dolist (key '("," ";"))
        (should (equal (jay/test-type-with-captain "After that." key " Then")
                       (concat "After that" key " Then")))))))

(ert-deftest jay/captain-preserves-org-source-block ()
  (should (equal (jay/test-type-with-captain "#+begin_src python\n" "count " "= 1\n#+end_src\n")
                 "#+begin_src python\ncount = 1\n#+end_src\n")))

(ert-deftest jay/captain-abbreviations-and-quoted-sentences ()
  (should (equal (jay/test-type-with-captain "It seems. " "maybe later. ")
                 "It seems. Maybe later. "))
  (should (equal (jay/test-type-with-captain "For instance, e.g. " "a book.")
                 "For instance, e.g. a book."))
  (should (equal (jay/test-type-with-captain "She said \"ready?\" " "then ")
                 "She said \"ready?\" then ")))

(ert-deftest jay/captain-preserves-common-prose-abbreviations ()
  (let ((global-abbrev-table (make-abbrev-table)))
    (define-abbrev global-abbrev-table "p" "on")
    (define-abbrev global-abbrev-table "m" "that")
    (dolist (line '("Ask Dr. jones today."
                    "We bought pears, etc. and then left."
                    "We left at 5 p.m. and drove home."))
      (should (equal (jay/test-type-with-captain "" line) line)))
    (should (equal (jay/test-type-with-captain "Move " "p ") "Move on "))))

(ert-deftest jay/dotted-abbreviations-preserve-the-following-case ()
  (dolist (line '("I went to L.A. this weekend."
                  "I went to L.A. This time I flew."
                  "The D.C. office called the F.B.I. yesterday."
                  "Acme Inc. announced the deal."
                  "I heard King Jr. speak."
                  "I heard King Sr. speak."
                  "It is approx. three miles."
                  "For example, e.g. this one, i.e. the blue one."
                  "At 9 a.m. we met and at 5 p.m. we left."
                  "We packed books, etc. for the weekend."
                  "I wrote Dr. and Mr. on the form."
                  "I saw Dr. Lee and Mr. Jones."))
    (should (equal (jay/test-type-with-captain "" line) line)))
  (should (equal (jay/test-type-with-captain "I went to L.A" "." " this weekend.")
                 "I went to L.A. this weekend."))
  (should (equal (jay/test-type-with-captain "" "I went to L.A. this weekend. today I flew home.")
                 "I went to L.A. this weekend. Today I flew home."))
  (should (equal (jay/test-type-with-captain "" "Was it L.A.? yes.")
                 "Was it L.A.? Yes.")))

(ert-deftest jay/unit-shortcuts-stay-literal-after-numbers ()
  (let ((global-abbrev-table (make-abbrev-table)))
    (define-abbrev global-abbrev-table "ms" "that's")
    (should (equal (jay/test-type-with-captain "It took 20 " "ms. ") "It took 20 ms. "))
    (should (equal (jay/test-type-with-captain "It took 20 " "ms\r") "It took 20 ms\n"))
    (should (equal (jay/test-type-with-captain "I think " "ms right. ")
                   "I think that's right. "))))

(ert-deftest jay/period-shortcuts-at-end-of-prose ()
  (let ((global-abbrev-table (make-abbrev-table)))
    (dolist (entry '(("e" "be") ("i" "I" downcase-save-excursion) ("p" "on")
                     ("g" "go") ("m" "that")))
      (apply #'define-abbrev global-abbrev-table entry))
    (dolist (case '(("It will " "e" "be") ("I think " "i" "I") ("I moved " "p" "on")))
      (pcase-let ((`(,before ,shortcut ,word) case))
        (dolist (ending '(("\r" "\n") (") " ") ") (" " " ")))
          (should (equal (jay/test-type-with-captain before (concat shortcut "." (car ending)))
                         (concat before word "." (cadr ending)))))))
    (should (equal (jay/test-type-with-captain "(Carry " "p.) ") "(Carry on.) "))
    (should (equal (jay/test-type-with-captain "1. It will " "e.\r")
                   "1. It will be.\n2. "))
    (dolist (token '("p.m." "e.g." "i.e."))
      (should (equal (jay/test-type-with-captain "See " (concat token "\r"))
                     (concat "See " token "\n")))
      (should (equal (jay/test-type-with-captain "(See " (concat token ")"))
                     (concat "(See " token ")"))))
    (should (equal (jay/test-type-with-captain "#+begin_src python\nprint(" "p.)" "\n#+end_src")
                   "#+begin_src python\nprint(p.)\n#+end_src"))))

(ert-deftest jay/captain-preserves-numbered-list-renumbering ()
  (should (equal (jay/test-type-with-captain "1. First item" "\r" "\n2. Another item\n")
                 "1. First item\n2. \n3. Another item\n")))

(ert-deftest jay/captain-starts-a-new-paragraph-after-earlier-punctuation ()
  (should (equal (jay/test-type-with-captain "It rained. We stayed inside.\n\n" "later ")
                 "It rained. We stayed inside.\n\nLater ")))

(ert-deftest jay/return-continues-numbered-checkboxes ()
  (dolist (separator '("." ")"))
    (with-temp-buffer
      (org-mode)
      (insert "1" separator " [X] First\n2" separator " [ ] Second")
      (goto-char (point-min))
      (end-of-line)
      (call-interactively (key-binding (kbd "RET")))
      (should (equal (buffer-string)
                     (concat "1" separator " [X] First\n2" separator
                             " [ ] \n3" separator " [ ] Second"))))))

(ert-deftest jay/captain-finishes-word-with-return ()
  (should (equal (jay/test-type-with-captain "They agreed. " "yes\r") "They agreed. Yes\n")))

(ert-deftest jay/captain-capitalizes-ordinary-words-at-sentence-start ()
  (dolist (pair '(("her" . "Her") ("their" . "Their") ("use" . "Use") ("or" . "Or")))
    (should (equal (jay/test-type-with-captain "We paused. " (concat (car pair) " "))
                   (concat "We paused. " (cdr pair) " ")))))

(ert-deftest jay/captain-distinguishes-inline-quotations-from-sentence-starts ()
  (should (equal (jay/test-type-with-captain "We paused. " "\"try again.\" then ")
                 "We paused. \"Try again.\" Then "))
  (should (equal (jay/test-type-with-captain "He said, " "\"why not?\"")
                 "He said, \"Why not?\""))
  (should (equal (jay/test-type-with-captain "It felt more like, " "\"ugh, that stings.\"")
                 "It felt more like, \"Ugh, that stings.\""))
  (should (equal (jay/test-type-with-captain "He shouted, " "“why not?”")
                 "He shouted, “Why not?”"))
  (should (equal (jay/test-type-with-captain "She described it as " "“excitement mixed with apprehension.”")
                 "She described it as “excitement mixed with apprehension.”"))
  (should (equal (jay/test-type-with-captain "She called \"wait!\" " "then ")
                 "She called \"wait!\" then ")))

(ert-deftest jay/captain-preserves-case-after-quoted-questions-and-exclamations ()
  (dolist (text '("\"Stop!\" the guard yelled." "\"Ready?\" my mother asked."
                  "\"Stop!\" The guard ran."))
    (should (equal (jay/test-type-with-captain "" text) text))))

(ert-deftest jay/captain-respects-mode-toggle ()
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (org-mode)
      (captain-mode -1)
      (insert "It rained. ")
      (execute-kbd-macro "maybe ")
      (should (equal (buffer-string) "It rained. maybe ")))))

(defmacro jay/captain-typing-case (id keys expected &optional before after)
  "Define a typing test with audit ID.  EXPECTED includes any text after point.
BEFORE defaults to a paragraph below an Org heading.  Insert BEFORE and AFTER
as existing text, then replay KEYS through the normal Org bindings."
  `(ert-deftest ,(intern (format "jay/captain-typing/%s" id)) ()
     (let ((global-abbrev-table (make-abbrev-table))
           (prefix ,(or before "* Diary\n\n")))
       ;; Include shortcuts that could expand inside literal dotted abbreviations.
       (dolist (entry '(("e" "be") ("eg" "e.g.") ("g" "go")
                        ("i" "I" downcase-save-excursion) ("ie" "i.e.")
                        ("m" "that") ("mr" "more") ("ms" "that's")
                        ("p" "on") ("s" "is") ("S" "S") ("u" "you") ("U" "U")))
         (apply #'define-abbrev global-abbrev-table entry))
       (should (equal (jay/test-type-with-captain prefix ,keys ,after)
                      (concat prefix ,expected))))))

(load (expand-file-name "fixtures/captain-typing-cases.el"
                        (file-name-directory load-file-name)) nil t)

(provide 'captain-typing-tests)
;;; captain-typing-tests.el ends here
