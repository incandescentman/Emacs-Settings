;;; pasteboard-comment-tests.el --- Comment preservation regressions -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(load (expand-file-name "../pasteboard-copy-and-paste-functions.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defconst pasteboard-test-response
  "Your comments sharpen the strategy considerably. And I agree with your pushback on my suggestion to just start sending emails.

You have a small number of valuable relationships with people who know your work. It makes sense to think carefully about how to approach them to maximize the chances of getting introductions. That's not overengineering. That's good salesmanship.

# yes, agreed. that said, I think we've now fully thought through the strategy. so I will send the emails today, with the strategy we just defined in mind.


I'd be cautious about building an entire niche around one person's observation, but it's absolutely worth testing. And your existing experience with skeptics provides a natural starting point.

# but it rings true. as a creative person, successful nonfiction writer, and Yale writing professor teaching AI, I obviously have something businessy tech bros and techie software engineers don't have. and I'm creative and sincere and people love me.


You could eventually ask permission to use something she says as a testimonial. But don't make that the premise of the call.

# but I'll be transparent that it might go that way. e.g. \"and if you're comfortable, maybe I'll turn it into a testimonial. doesn't have to use your name or organization name!\" maybe something like that 


** One bigger addition: optimize for a conversation, not just a yes
# this is an excellent point. Also, it points to a larger referral strategy. I know tons of successful people and friends at various organizations. I want to eventually ask them for referrals. not just from past clients. this will be phase 2 of my referral-seeking strategy.


I'd start with Joel or Jenny, whichever relationship is stronger.

# I'll email both today.")

(ert-deftest pasteboard-response-comments-with-and-without-org-heading ()
  (dolist (text (list pasteboard-test-response
                     (replace-regexp-in-string
                      "^\\*\\* One bigger addition:.*\n" "" pasteboard-test-response)))
    (let* ((output (pasteboard--clean-string text))
           (comments (seq-filter (lambda (line) (string-prefix-p "# " line))
                                 (split-string text "\n"))))
      (should (= (length comments) 5))
      (dolist (comment comments)
        (should (member comment (split-string output "\n")))))))

(ert-deftest pasteboard-mixed-markdown-and-comments ()
  (let* ((comment "# yes, keep **this** and [this](https://example.com), “quotes”, and &#x20; exactly as written.  ")
         (text (concat "# Title\n\n### Details\n\n**bold**\n\n- first\n- second\n\n"
                       comment "\n# yes\n# agreed\n"))
         (output (pasteboard--clean-string text)))
    (should (eq (plist-get (pasteboard--analyse-clipboard-text text) :style) 'markdown))
    (should (member comment (split-string output "\n")))
    (should (member "* Title" (split-string output "\n")))
    (should (member "*** Details" (split-string output "\n")))
    (should (member "# yes" (split-string output "\n")))
    (should (member "# agreed" (split-string output "\n")))
    (should (= (plist-get (pasteboard--analyse-clipboard-text comment) :md-score) 0))))

(ert-deftest pasteboard-org-context-and-ordered-lists ()
  (should (eq (plist-get (pasteboard--analyse-clipboard-text "** Section\n# agreed\n") :style) 'org))
  (should (string-match-p "# agreed" (pasteboard--clean-string "** Section\n# agreed\n")))
  (dolist (case '(("1. item" . ordered-bullet) ("dd. item" . text)))
    (with-temp-buffer
      (insert (car case))
      (should (eq (pasteboard--line-kind-at-pos (point-min)) (cdr case)))))
  (should (= (plist-get (pasteboard--analyse-clipboard-text "1. item\n2. item") :md-score) 2))
  (should (= (plist-get (pasteboard--analyse-clipboard-text "dd. item") :md-score) 0)))

(ert-deftest pasteboard-comment-shape-and-code-protection ()
  (dolist (comment '("# Agreed." "# Why?" "# Yes!" "# Note:"))
    (should (equal (pasteboard--clean-string comment) comment)))
  (let ((code "#+begin_src text\n# Keep this.&#x20;\n#+end_src\n"))
    (should (equal (pasteboard--clean-string code) code)))
  (should (equal (pasteboard--clean-string "Test.&#x20;") "Test.")))

(ert-deftest pasteboard-uppercase-heading-boundary ()
  ;; Bind case-fold-search true to verify the classifier is explicitly case-sensitive.
  (let ((case-fold-search t))
    (dolist (comment '("# yes" "# agreed" "# yes, agreed. that said…" "# I'll email both today." "# What next?"))
      (should (equal (pasteboard--clean-string comment) comment))
      (should (= (plist-get (pasteboard--analyse-clipboard-text comment) :md-score) 0)))
    (should (equal (pasteboard--clean-string "# Title") "* Title"))
    ;; Known edge case: a capitalized, unpunctuated comment looks like a title.
    (should (equal (pasteboard--clean-string "# Love this") "* Love this"))))

(ert-deftest pasteboard-preserves-final-letters-in-bold-headings ()
  (should (equal (split-string (pasteboard--clean-string "## **1. Cutout**\n## **2. WATT**") "\n" t)
                 '("** *1. Cutout*" "** *2. WATT*")))
  (dolist (separator '(" " "\t"))
    (should (equal (pasteboard--clean-string (concat "** Cutout" separator "**") 'org)
                   "** Cutout"))))


(ert-deftest pasteboard-markdown-prose-backslashes ()
  (let* ((text "1\\. You're using his own enthusiasm as the foundation for the request.\n\n2\\. The Shruti anecdote is the heart of the email. Don't cut it.\n\n3\\. You make the referral feel like a low-stakes introduction.\n\n## My suggested revision\n\nBest,\\\nJay\n")
         (output (pasteboard--clean-string text)))
    (should (eq (plist-get (pasteboard--analyse-clipboard-text text) :style) 'markdown))
    (should (string-match-p "1\\. You're using" output))
    (should (string-match-p "2\\. The Shruti" output))
    (should (string-match-p "3\\. You make" output))
    (should (string-match-p "Best,\nJay" output))
    (should-not (string-match-p (regexp-quote "\\") output)))
  (dolist (literal '("# yes, keep 1\\. and this\\"
                     "#+begin_src text\n1\\. item\nBest,\\\nJay\n#+end_src"
                     "Path C:\\Users\\jay"
                     "Two slashes\\\\\nnext"
                     "Literal \\command"))
    (should (string-match-p (regexp-quote literal)
                            (pasteboard--clean-string (concat "## Details\n\n" literal)))))
  (should (string-match-p
           (regexp-quote "#+begin_src text\n1\\. item\nBest,\\\nJay\n#+end_src")
           (pasteboard--clean-string "## Details\n\n```text\n1\\. item\nBest,\\\nJay\n```")))
  (should (equal (pasteboard--clean-string "1\\. item\nBest,\\\nJay" 'org)
                 "1. item\nBest,\\\nJay")))

(ert-deftest pasteboard-escaped-list-without-other-markdown ()
  (dolist (text (list "Yes. They're two distinct competitive advantages, and we should articulate both rather than collapsing them into one.\n\n1\\. You can reach people who are skeptical of AI. Your sincerity, warmth, and non-threatening manner lower their defenses. You take their concerns seriously rather than trying to convert them into AI enthusiasts. Shruti's experience illustrates this beautifully.\n\n2\\. You're a creative professional teaching other creative professionals. You're a successful nonfiction writer and writing professor, not a technologist or management consultant. Writers, editors, artists, and other creatives recognize you as one of their own. You understand their values, their craft, and what they fear losing to AI. That gives you credibility that a conventional AI trainer may lack.\n\nThese advantages overlap, but they're not interchangeable. Plenty of creative professionals are enthusiastic about AI already. Your ability to connect with them doesn't depend on their skepticism.\n\nFor Joel's email, I'd preserve the Shruti anecdote as the illustration of the first advantage, then explicitly introduce the second when describing the audiences you want to reach.\n\nThat gives Joel two different reasons someone in his network might benefit from meeting you, and two different kinds of people to think of."
                      "1\\. You can reach people who are skeptical of AI."))
    (should (equal (pasteboard--clean-string text)
                   (replace-regexp-in-string (regexp-quote "\\.") "." text t t)))
    (should (equal (pasteboard--clean-string text 'org)
                   (replace-regexp-in-string (regexp-quote "\\.") "." text t t)))))

(ert-deftest pasteboard-markdown-punctuation-escapes ()
  ;; ChatGPT's copy button escapes brackets and colons in prose
  ;; (2026-12-05, a paste about tortilla chips).
  (let* ((text "Yes. Nutrition researchers include corn and tortilla chips in that category. \\[[[https://www.ncbi.nlm.nih.gov/books/NBK560326/?utm_source=chatgpt.com][Got Junk?]]; [[https://nutrition.org/junk-food/?utm_source=chatgpt.com][Junk food: Do we know it when we see it?]]\\]\n\nThey are typically\\:\n\n- Deep-fried in oil.\n- Often high in sodium.\n\nTwo minor technical qualifications\\:\n")
         (output (pasteboard--clean-string text)))
    (should (eq (plist-get (pasteboard--analyse-clipboard-text text) :style) 'markdown))
    (should-not (string-match-p (regexp-quote "\\") output))
    (should (string-match-p (regexp-quote "category. [[[https://www.ncbi") output))
    (should (string-match-p (regexp-quote "we see it?]]]") output))
    (should (string-match-p "They are typically:\n" output)))
  ;; LaTeX math, inline code, Org markup characters and doubled
  ;; backslashes keep their backslashes.
  (dolist (literal '("The area is \\(\\pi r^2\\) here"
                     "where \\( x \\) is the input"
                     "\\[\nE = mc^2\n\\]"
                     "Run `a\\:b` now"
                     "Use ``a\\.b`` as the regex"
                     "Span ``x`y\\.z`` with an inner backtick"
                     "Mixed `a\\:b` and ``c\\:d`` spans"
                     "Keep \\*stars\\* and \\_under\\_"
                     "Two slashes\\\\[ok"))
    (should (string-match-p (regexp-quote literal)
                            (pasteboard--clean-string literal 'markdown))))
  ;; Escapes after a closed code span are prose again.
  (should (string-match-p (regexp-quote "``code\\.x`` then note:")
                          (pasteboard--clean-string "``code\\.x`` then note\\:" 'markdown)))
  ;; Org pastes are left alone.
  (should (equal (pasteboard--clean-string "Note\\: x" 'org) "Note\\: x")))

(ert-deftest pasteboard-prose-ranks-and-dash-bullets ()
  (let ((text "*Current \\#2: Optimize for sustainability, not theoretical perfection.*\n\nMove this to \\#1.\n\n  \\- Roasted cauliflower tastes better than tortilla chips anyway.")
        (expected "*Current #2: Optimize for sustainability, not theoretical perfection.*\n\nMove this to #1.\n\n  - Roasted cauliflower tastes better than tortilla chips anyway."))
    (dolist (heading '("** What I would change" "## What I would change" ""))
      (should (string-suffix-p expected
                               (pasteboard--clean-string (concat heading "\n\n" text))))))
  (dolist (literal '("\\# not a comment" "\\#+TITLE: not a directive"
                     "Mid-line \\- dash" "Doubled \\\\#2"
                     "Use `rank \\#2` or ~rank \\#2~ or =rank \\#2= here."
                     "\\( x = \\#2 \\)" "C:\\#2"))
    (should (equal literal (pasteboard--clean-string literal 'org)))))

(ert-deftest pasteboard-escaped-org-heading-and-markdown-emphasis ()
  (let ((pasteboard-convert-markdown-inline-emphasis t)
        (title "New interventions / skills to focus on this week"))
    (dolist (style '(nil markdown org))
      (let* ((input (concat "\\*\\*\\* " title "\n\n1. **Have a strategy going in.**"))
             (result (pasteboard--clean-string input style)))
        (should (string-prefix-p (concat "*** " title "\n") result))
        (unless (eq style 'org)
          (should (string-match-p (regexp-quote "1. *Have a strategy going in.*") result)))))
    (dolist (literal '("Keep \\*literal\\* and \\*\\*\\* here."
                       "\\*\\*\\*" "  \\*\\*\\* Indented"
                       "Use `\\*\\*\\* heading` in code."
                       "#+begin_src text\n\\*\\*\\* heading\n#+end_src"))
      (should (equal (pasteboard--clean-string literal 'markdown) literal)))))
