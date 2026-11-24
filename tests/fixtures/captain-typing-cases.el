;;; captain-typing-cases.el --- Keystrokes for the Org typing suite -*- lexical-binding: t; -*-
;; Loaded by captain-typing-tests.el. IDs match the original strict audit.
;; Both diary cases use fictional text with the same punctuation and Org structure.

(defconst jay/test-diary-keys
  "woke up to rain on the roof. a little less like \"OK, I'm ready, this is working,\" and a little more like, \"ugh, I'm not sure the paint will dry today. could I finish the sign tomorrow instead? let's see, tomorrow is Tuesday, but Thursday is opening day, so I can't paint the 500 signs on Thursday. maybe tomorrow and Friday?\"")

(defconst jay/test-diary-expected
  "Woke up to rain on the roof. A little less like \"OK, I'm ready, this is working,\" and a little more like, \"Ugh, I'm not sure the paint will dry today. Could I finish the sign tomorrow instead? Let's see, tomorrow is Tuesday, but Thursday is opening day, so I can't paint the 500 signs on Thursday. Maybe tomorrow and Friday?\"")

(defconst jay/test-diary-after
  "\n\nThe signs are in the shed.\n\n*** Afternoon\nCheck the paint again.\n")

;; The originally reported sentence boundary.
(jay/captain-typing-case a1 "in retrospect, this seems. maybe it's fine" "In retrospect, this seems. Maybe it's fine")
(jay/captain-typing-case a2 "In retrospect, this seems. maybe it's " "In retrospect, this seems. Maybe it's ")

;; Multi-sentence paragraph at a heading and between existing entries.
(jay/captain-typing-case b1 jay/test-diary-keys jay/test-diary-expected
  "* Project diary\n\n** <2026-11-23 Mon>\n500 signs!\n\n*** Morning\n")
(jay/captain-typing-case b2 jay/test-diary-keys (concat jay/test-diary-expected jay/test-diary-after)
  "#+title: Project diary\n\n* Sign painting\n** Sunday\n\n*** Evening\nThe first coat is dry.\n\n** Monday\nThe forecast changed.\n\n*** Morning\n"
  jay/test-diary-after)

;; Sentence endings and quotations.
(jay/captain-typing-case c1 "It ended. then it began." "It ended. Then it began.")
(jay/captain-typing-case c2 "Is it over? then what." "Is it over? Then what.")
(jay/captain-typing-case c3 "It worked! then it broke." "It worked! Then it broke.")
(jay/captain-typing-case c4 "He said, \"It ended.\" then he left." "He said, \"It ended.\" Then he left.")
(jay/captain-typing-case c7 "\"It ended. then it began.\"" "\"It ended. Then it began.\"")
(jay/captain-typing-case c8 "It ended. \"why?\" she asked." "It ended. \"Why?\" she asked.")
(jay/captain-typing-case c9 "He said, \"why not?\"" "He said, \"Why not?\"")

;; First words with different lengths and endings.
(jay/captain-typing-case d1 "It ended. her dog barked." "It ended. Her dog barked.")
(jay/captain-typing-case d2 "It ended. their dog barked." "It ended. Their dog barked.")
(jay/captain-typing-case d3 "It ended. hear that?" "It ended. Hear that?")
(jay/captain-typing-case d4 "It ended. year after year it rained." "It ended. Year after year it rained.")
(jay/captain-typing-case d5 "It ended. ear wax builds up." "It ended. Ear wax builds up.")
(jay/captain-typing-case d6 "It ended. a dog barked." "It ended. A dog barked.")
(jay/captain-typing-case d7 "It ended. i went home." "It ended. I went home.")
(jay/captain-typing-case d8 "It ended. or did it?" "It ended. Or did it?")
(jay/captain-typing-case d9 "It ended. looking back, it was fine." "It ended. Looking back, it was fine.")
(jay/captain-typing-case d10 "It ended. use it well." "It ended. Use it well.")
(jay/captain-typing-case d11 "It ended. file it away." "It ended. File it away.")
(jay/captain-typing-case d12 "It ended. load the car." "It ended. Load the car.")

;; True abbreviations, similar word endings, and expansion shortcuts.
(jay/captain-typing-case e1 "We fixed the problems. then we left." "We fixed the problems. Then we left.")
(jay/captain-typing-case e2 "We sold the items. then we left." "We sold the items. Then we left.")
(jay/captain-typing-case e3 "It was red vs. green." "It was red vs. green.")
(jay/captain-typing-case e6 "It was the total. then we paid." "It was the total. Then we paid.")
(jay/captain-typing-case e7 "I met Ms. smith today." "I met Ms. smith today.")
(jay/captain-typing-case e8 "I met Mr. jones today." "I met Mr. jones today.")
(jay/captain-typing-case e9 "Fruit, e.g. this apple." "Fruit, e.g. this apple.")
(jay/captain-typing-case e10 "Fruit, i.e. that apple." "Fruit, i.e. that apple.")
(jay/captain-typing-case e11 "The U.S. policy changed." "The U.S. policy changed.")
(jay/captain-typing-case e12 "I waited... then I left." "I waited... then I left.")
(jay/captain-typing-case e9j "Fruit, eg this apple." "Fruit, e.g. this apple.")
(jay/captain-typing-case e10j "Fruit, ie that apple." "Fruit, i.e. that apple.")

;; Punctuation on the word following an abbreviation or ellipsis.
(jay/captain-typing-case k1 "Fruit, ie apples, and pears." "Fruit, i.e. apples, and pears.")
(jay/captain-typing-case k2 "It was us vs. them, sadly." "It was us vs. them, sadly.")
(jay/captain-typing-case k3 "I waited... then, I left." "I waited... then, I left.")
(jay/captain-typing-case k4 "Fruit, eg apples." "Fruit, e.g. apples.")

;; A new sentence shortly after an abbreviation or ellipsis.
(jay/captain-typing-case f1 "Mr. Lee left! then he came back." "Mr. Lee left! Then he came back.")
(jay/captain-typing-case f2 "Was it the U.S.? yes, it was." "Was it the U.S.? Yes, it was.")
(jay/captain-typing-case f3 "Wait... no! then go." "Wait... no! Then go.")
(jay/captain-typing-case f4 "See Ms. Ford. then call." "See Ms. Ford. Then call.")
(jay/captain-typing-case f5 "Mr. Leopold Bloomfield left! then he came back." "Mr. Leopold Bloomfield left! Then he came back.")

;; Org structure, numbers, and the start of a line.
(jay/captain-typing-case g1 "then it began." "Then it began."
  "")
(jay/captain-typing-case g2 "then it began." "Then it began."
  "* Diary\n\nIt ended.\n\n")
(jay/captain-typing-case g3 "then it began." "Then it began."
  "* Diary\n")
(jay/captain-typing-case g4 "then it began." "Then it began."
  "* Diary\n\nIt ended.\n")
(jay/captain-typing-case g5b "It ended. then it began." "It ended. Then it began."
  "* Diary\n\n- ")
(jay/captain-typing-case g6b "The count was 3. then it rose." "The count was 3. Then it rose.")
(jay/captain-typing-case g7 "I ran 2.5 miles. then I rested." "I ran 2.5 miles. Then I rested.")
(jay/captain-typing-case g10 "foo. bar baz" "foo. bar baz\n#+end_src\n"
  "* Diary\n\n#+begin_src emacs-lisp\n" "\n#+end_src\n")

;; One-word sentences and typing in front of existing text.
(jay/captain-typing-case h1 "It ended. yes. then it began." "It ended. Yes. Then it began.")
(jay/captain-typing-case h2 "It ended. no! then it began." "It ended. No! Then it began.")
(jay/captain-typing-case h3 "It ended. why? then it began." "It ended. Why? Then it began.")
(jay/captain-typing-case h4 "It ended. where? nowhere." "It ended. Where? Nowhere.")
(jay/captain-typing-case h5 "then " "Then Neil said so."
  "* Diary\n\nIt ended. " "Neil said so.")
(jay/captain-typing-case h6 "." ". Then it began."
  "* Diary\n\nIt ended" " then it began.")

;; Follow-up replays for one-letter shortcuts. Return is a keystroke (\r);
;; the expected buffer contains a newline (\n).
(jay/captain-typing-case return-e "e.\r" "be.\n" "It will ")
(jay/captain-typing-case return-i "i.\r" "I.\n" "I think ")
(jay/captain-typing-case return-p "p.\r" "on.\n" "I moved ")
(jay/captain-typing-case paren-p "p.) " "on.) " "(Carry ")
(jay/captain-typing-case typed-paren "(Carry p.) " "(Carry on.) " "")
(jay/captain-typing-case paren-e "e.)" "be.)" "(It will ")
(jay/captain-typing-case paren-i "i.)" "I.)" "(I think ")
(jay/captain-typing-case space-p "p. " "on. " "I moved ")
(jay/captain-typing-case space-e "e. " "be. " "It will ")
(jay/captain-typing-case literal-pm "p.m.\r" "p.m.\n" "See ")
(jay/captain-typing-case literal-eg "e.g.\r" "e.g.\n" "See ")
(jay/captain-typing-case literal-ie "i.e.\r" "i.e.\n" "See ")
(jay/captain-typing-case list-e "e.\r" "be.\n2. " "1. It will ")

;;; captain-typing-cases.el ends here
