;;; verify-info.el --- walk info-nav-exercise.info the way the lessons do  -*- lexical-binding: t -*-

(require 'info)

(defun here () (substring-no-properties Info-current-node))

(info verify-file)
(verify "opens at Top" (here) "Top")
(execute-kbd-macro "1")
(verify "menu digit 1" (here) "How To Use")

(verify-safely "lesson 1 end-of-node text"
  (Info-goto-node "Lesson 1 Within a Node")
  (goto-char (point-max))
  (verify "lesson 1 ends with the b-then-n hint"
          (and (search-backward "Press `b' to return to the top of this node" nil t) t) t))

(verify-safely "stepping stones"
  (Info-goto-node "Stone One")
  (dotimes (_ 5) (Info-next))
  (verify "n x5 from Stone One" (here) "Stone Six")
  (Info-up)
  (verify "u from Stone Six" (here) "Lesson 2 Next Prev Up"))

(verify-safely "fruit basket menus"
  (Info-goto-node "Fruit Basket")
  (execute-kbd-macro "321")
  (verify "3 2 1 from Fruit Basket" (here) "Avocado")
  (dotimes (_ 4) (Info-up))
  (verify "u x4 back up" (here) "Lesson 3 Menus"))

(verify-safely "] through lesson 4"
  (Info-goto-node "Lesson 4 Reading Everything")
  (let (seen)
    (dotimes (_ 7) (Info-forward-node) (push (here) seen))
    (verify "] x7 order" (nreverse seen)
            '("Comet Head" "Coma" "Nucleus" "Comet Tail" "Dust Tail" "Ion Tail"
              "Lesson 5 Cross References"))))

(verify-safely "cross references"
  (Info-goto-node "Lesson 5 Cross References")
  (Info-follow-reference "the spice rack")
  (verify "f the spice rack" (here) "Spice Rack")
  (Info-follow-reference "The golden-red threads")
  (verify "f golden-red threads" (here) "Saffron Jar"))

(verify-safely "search"
  (Info-goto-node "Lesson 8 Searching")
  (goto-char (point-min))
  (Info-search "quokka")
  (verify "s quokka lands in the hidden node" (here) "Lantern Room"))

(verify-safely "index"
  (Info-goto-node "Lesson 9 The Index")
  (Info-index "birds")
  (let ((hits (list (here))))
    (dotimes (_ 2) (Info-index-next 1) (push (here) hits))
    (verify "i birds then , ," (nreverse hits)
            '("Hawk Hollow" "Songbird Grove" "Falconry Mews")))
  (Info-index "goto")
  (verify "i goto" (here) "Lesson 7 Go To Node"))

(verify-safely "toc"
  (Info-toc)
  (goto-char (point-min))
  (verify "T lists Sequoia" (and (search-forward "Sequoia" nil t) t) t))

(verify-safely "final"
  (Info-goto-node "EMACS ROCKS")
  (verify "g EMACS ROCKS" (here) "EMACS ROCKS")
  (Info-goto-node "Top")
  (Info-final-node)
  (verify "] to the last node" (here) "Index"))

(verify-safely "no stray cross references"
  ;; Every *Note in the file must be one the build script wrote on purpose:
  ;; the tutorial's own references all point at real nodes.
  (with-temp-buffer
    (insert-file-contents verify-file)
    (let (bad (n 0))
      ;; Both forms: *Note Node::  and  *Note label: Node.
      (while (re-search-forward
              "\\*[Nn]ote[ \n]+\\([^:]+\\):\\(?::\\|[ \n]+\\([^.,]+\\)[.,]\\)" nil t)
        (cl-incf n)
        (let ((node (replace-regexp-in-string
                     "[ \n]+" " " (or (match-string 2) (match-string 1)))))
          (unless (save-excursion
                    (goto-char (point-min))
                    (re-search-forward (concat "Node: " (regexp-quote node) "[,\n]") nil t))
            (push node bad))))
      (verify "found the tutorial's cross references" (> n 5) t)
      (verify "every *Note names a real node" bad nil))))

(verify-finish "info-nav")
