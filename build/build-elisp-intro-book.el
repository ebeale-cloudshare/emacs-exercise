;;; build-elisp-intro-book.el --- build the Org edition of the Emacs Lisp Intro  -*- lexical-binding: t; coding: utf-8 -*-

;; Reads the Texinfo source in build/elisp-intro-book/ and the checked
;; exercises in elisp-intro-exercise/, and writes one Org file per
;; chapter plus index.org into elisp-intro-book/.
;; build-elisp-intro-book.py implements the same algorithm and must
;; produce byte-identical files: change both.  Functions here are in the
;; same order and have the same names as there.
;;
;; Usage: emacs --batch -Q -l build/build-elisp-intro-book.el [OUTPUT-DIR]

(require 'cl-lib)
(require 'subr-x)

(setq case-fold-search nil)

(defconst eib-here (file-name-directory (or load-file-name buffer-file-name)))
(defconst eib-root (file-name-directory (directory-file-name eib-here)))
(defconst eib-src (expand-file-name "elisp-intro-book" eib-here))
(defconst eib-course (expand-file-name "elisp-intro-exercise" eib-root))

(defconst eib-title "Programming in Emacs Lisp: an interactive Org edition")
(defconst eib-setup "#+PROPERTY: header-args:emacs-lisp :ei-setup (require 'elisp-intro (expand-file-name \"../elisp-intro-exercise/elisp-intro.el\"))")

(defconst eib-keep '("ifnottex" "ifinfo" "ifnothtml"))
(defconst eib-drop '("iftex" "ifhtml" "ifnotinfo" "tex" "html" "ignore" "titlepage" "direntry"))
(defconst eib-drop-line
  '("setfilename" "settitle" "syncodeindex" "finalout" "smallbook"
    "afourpaper" "dircategory" "documentencoding" "headings"
    "evenheading" "oddheading" "global" "shortcontents" "contents"
    "printindex" "insertcopying" "bye" "need" "noindent" "sp"
    "page" "cindex" "findex" "vindex" "kindex" "group"
    "fonttextsize" "hyphenation" "flushright" "vskip"))
(defconst eib-level
  '(("top" . 0) ("chapter" . 0) ("unnumbered" . 0) ("appendix" . 0)
    ("section" . 1) ("unnumberedsec" . 1) ("appendixsec" . 1) ("heading" . 1)
    ("subsection" . 2) ("unnumberedsubsec" . 2) ("appendixsubsec" . 2)
    ("subsubsection" . 3) ("unnumberedsubsubsec" . 3) ("appendixsubsubsec" . 3)))
(defconst eib-symbols
  '(("dots" . "…") ("enddots" . "....") ("result" . "⇒") ("expansion" . "↦")
    ("error" . "error→") ("point" . "∗") ("minus" . "−") ("bullet" . "•")
    ("copyright" . "©") ("TeX" . "TeX") ("LaTeX" . "LaTeX") ("gnu" . "GNU")
    ("equiv" . "≡") ("print" . "⊣") ("comma" . ",") ("tie" . " ")
    ("registeredsymbol" . "®")))
(defconst eib-verbatim '("code" "samp" "command" "env" "option" "kbd" "key" "file" "t" "verb" "url"))
(defconst eib-italic '("emph" "i" "dfn" "cite" "var"))
(defconst eib-bold '("strong" "b"))
(defconst eib-unwrap '("r" "w" "asis" "acronym" "abbr" "sansserif" "slanted"))
(defconst eib-pre " \t\n-('\"{")
(defconst eib-post " \t\n-.,:!?;'\")}\\[")
(defconst eib-zwsp "\u200b")
(defconst eib-ws "[ \t\n\r\f\v]+")

(defun eib-split-ws (s) (split-string s eib-ws t))
(defun eib-strip (s) (string-trim s eib-ws eib-ws))
(defun eib-rstrip (s) (string-trim-right s eib-ws))
(defun eib-in (c chars) (and c (cl-find c chars)))
(defun eib-at (s i) (and (>= i 0) (< i (length s)) (aref s i)))
(defun eib-sub (s a b) (substring s (min a (length s)) (min b (length s))))

(defun eib-slug (name)
  (string-trim (replace-regexp-in-string "[^a-z0-9]+" "-" (downcase name)) "-+" "-+"))

(defun eib-die (msg &rest args)
  (error "build-elisp-intro-book: %s" (apply #'format msg args)))

;;;; Stage A

(defun eib-read-lines (name)
  (with-temp-buffer
    (let ((coding-system-for-read 'utf-8))
      (insert-file-contents (expand-file-name name eib-src)))
    (split-string (buffer-string) "\n")))

(defun eib-command-of (s)
  (and (string-match "\\`@\\([a-zA-Z]+\\)" s) (match-string 1 s)))

(defun eib-preprocess (name flags out copying state)
  "Append the lines Info would see to OUT or COPYING (boxes: (list . nil))."
  (dolist (line (eib-read-lines name))
    (let* ((s (eib-strip line))
           (cmd (eib-command-of s))
           (stack (plist-get (car state) :stack)))
      (cl-block line
        (when (or (member cmd eib-keep) (member cmd eib-drop) (member cmd '("ifset" "ifclear")))
          (push (cond ((member cmd eib-keep) t)
                      ((member cmd eib-drop) nil)
                      (t (eq (and (gethash (nth 1 (eib-split-ws s)) flags) t)
                             (equal cmd "ifset"))))
                stack)
          (setcar state (plist-put (car state) :stack stack))
          (cl-return-from line))
        (when (equal cmd "end")
          (let* ((w (eib-split-ws s))
                 (what (if (> (length w) 1) (nth 1 w) "")))
            (when (or (member what eib-keep) (member what eib-drop) (member what '("ifset" "ifclear")))
              (setcar state (plist-put (car state) :stack (cdr stack)))
              (cl-return-from line))
            (when (and (equal what "copying") (cl-every #'identity stack))
              (setcar state (plist-put (car state) :copying nil))
              (cl-return-from line))))
        (unless (cl-every #'identity stack) (cl-return-from line))
        (when (or (member cmd '("c" "comment")) (string-prefix-p "\\input" s))
          (cl-return-from line))
        (when (equal cmd "set")
          (string-match "\\`@set[ \t\n\r\f\v]+\\([^ \t\n\r\f\v]+\\)\\(?:[ \t\n\r\f\v]+\\(.*\\)\\)?" s)
          (puthash (match-string 1 s) (or (match-string 2 s) "") flags)
          (cl-return-from line))
        (when (equal cmd "clear")
          (remhash (nth 1 (eib-split-ws s)) flags)
          (cl-return-from line))
        (when (equal cmd "include")
          (eib-preprocess (nth 1 (eib-split-ws s)) flags out copying state)
          (cl-return-from line))
        (when (equal cmd "copying")
          (setcar state (plist-put (car state) :copying t))
          (cl-return-from line))
        (when (or (member cmd eib-drop-line) (equal s "@end group") (equal s "@end flushright"))
          (cl-return-from line))
        (if (plist-get (car state) :copying)
            (push line (car copying))
          (push line (car out)))))))

;;;; Inline

(defun eib-matching-brace (s i)
  "S[I] is {; return the index of its matching }."
  (let ((depth 0) (n (length s)) found)
    (while (and (not found) (< i n))
      (let ((c (aref s i)))
        (cond ((and (eq c ?@) (< (1+ i) n)) (setq i (+ i 2)))
              ((eq c ?{) (setq depth (1+ depth) i (1+ i)))
              ((eq c ?}) (setq depth (1- depth))
               (if (= depth 0) (setq found i) (setq i (1+ i))))
              (t (setq i (1+ i))))))
    (or found (eib-die "unbalanced braces in: %S" (eib-sub s 0 80)))))

(defun eib-split-args (s)
  (let ((args nil) (depth 0) (cur "") (i 0) (n (length s)))
    (while (< i n)
      (let ((c (aref s i)))
        (if (and (eq c ?@) (< (1+ i) n))
            (setq cur (concat cur (substring s i (+ i 2))) i (+ i 2))
          (cond ((eq c ?{) (setq depth (1+ depth)))
                ((eq c ?}) (setq depth (1- depth))))
          (if (and (eq c ?,) (= depth 0))
              (progn (push (eib-strip cur) args) (setq cur ""))
            (setq cur (concat cur (string c))))
          (setq i (1+ i)))))
    (push (eib-strip cur) args)
    (nreverse args)))

(cl-defstruct eib-ctx book file (footnotes nil))

(defun eib-link-target (ctx node)
  (let* ((book (eib-ctx-book ctx))
         (anchor (gethash node (plist-get book :anchors))))
    (if anchor
        (if (equal (car anchor) (eib-ctx-file ctx))
            (cdr anchor)
          (format "file:%s::%s" (car anchor) (cdr anchor)))
      (let ((target (gethash node (plist-get book :nodes) 'missing)))
        (when (eq target 'missing) (eib-die "xref to unknown node %S" node))
        (cond ((null (cdr target)) (format "file:%s" (car target)))
              ((equal (car target) (eib-ctx-file ctx)) (concat "#" (cdr target)))
              (t (format "file:%s::#%s" (car target) (cdr target))))))))

(defun eib-text-quotes (s)
  (thread-last s
               (string-replace "``" "“")
               (string-replace "''" "”")
               (string-replace "---" "—")
               (string-replace "--" "–")
               (string-replace "`" "‘")))

(defun eib-parse (ctx s mode)
  "Return a list of pieces: strings, (mark KIND TEXT) and (fn N)."
  (let ((out nil) (buf nil) (i 0) (n (length s)))
    (cl-flet ((flush ()
                (when buf
                  (let ((str (apply #'string (nreverse buf))))
                    (push (if (eq mode 'text) (eib-text-quotes str) str) out))
                  (setq buf nil))))
      (while (< i n)
        (let ((c (aref s i)))
          (cond
           ((and (eq c ?@) (< (1+ i) n))
            (let ((d (aref s (1+ i))))
              (cond
               ((eib-in d "@{}.!?") (push d buf) (setq i (+ i 2)))
               ((eib-in d ":*-/|") (setq i (+ i 2)))
               ((eib-in d " \t\n") (push ?\s buf) (setq i (+ i 2)))
               (t
                (let ((j (1+ i)))
                  (while (and (< j n) (let ((x (aref s j))) (or (<= ?a x ?z) (<= ?A x ?Z))))
                    (setq j (1+ j)))
                  (when (= j (1+ i)) (eib-die "odd @ in %S" (eib-sub s i (+ i 20))))
                  (let ((name (substring s (1+ i) j)) arg)
                    (if (and (< j n) (eq (aref s j) ?{))
                        (let ((k (eib-matching-brace s j)))
                          (setq arg (substring s (1+ j) k) i (1+ k)))
                      (setq i j))
                    (flush)
                    (dolist (p (eib-command ctx name arg mode)) (push p out))))))))
           ((eib-in c "{}") (setq i (1+ i)))
           (t (push c buf) (setq i (1+ i))))))
      (flush))
    (nreverse out)))

(defun eib-plain (ctx s)
  (eib-resolve (eib-parse ctx s 'code)))

(defun eib-command (ctx name arg mode)
  (cond
   ((assoc name eib-symbols) (list (cdr (assoc name eib-symbols))))
   ((null arg) (eib-die "@%s without braces" name))
   ((equal name "value") (list (gethash arg (plist-get (eib-ctx-book ctx) :flags))))
   ((member name eib-verbatim)
    (let ((inner (eib-plain ctx arg)))
      (if (eq mode 'text) (list (list 'mark 'verbatim inner)) (list inner))))
   ((equal name "var")
    (let ((inner (eib-plain ctx arg)))
      (if (eq mode 'text) (list (list 'mark 'italic inner)) (list (upcase inner)))))
   ((equal name "sc") (list (upcase (eib-plain ctx arg))))
   ((or (member name eib-italic) (member name eib-bold))
    (let ((inner (eib-plain ctx arg))
          (kind (if (member name eib-italic) 'italic 'bold)))
      (if (eq mode 'text) (list (list 'mark kind inner)) (list inner))))
   ((member name eib-unwrap) (eib-parse ctx arg mode))
   ((member name '("xref" "pxref" "ref"))
    (let* ((a (append (eib-split-args arg) (list "" "" "" "")))
           (node (string-join (eib-split-ws (eib-plain ctx (nth 0 a))) " "))
           (label (string-join (eib-split-ws (eib-plain ctx (nth 2 a))) " ")))
      (when (equal label "") (setq label node))
      (if (not (eq mode 'text))
          (list label)
        (let ((prefix (cdr (assoc name '(("xref" . "See ") ("pxref" . "see ") ("ref" . "")))))
              (target (if (not (equal (nth 3 a) ""))
                          (format "info:%s#%s" (eib-plain ctx (nth 3 a)) node)
                        (eib-link-target ctx node))))
          (list prefix (format "[[%s][%s]]" target label))))))
   ((equal name "uref")
    (let* ((a (append (eib-split-args arg) (list "")))
           (url (eib-plain ctx (nth 0 a)))
           (label (eib-plain ctx (nth 1 a))))
      (list (if (equal label "") (format "[[%s]]" url) (format "[[%s][%s]]" url label)))))
   ((equal name "email")
    (let ((addr (eib-plain ctx (car (eib-split-args arg)))))
      (list (format "[[mailto:%s][%s]]" addr addr))))
   ((equal name "anchor") (list (format "<<%s>>" (eib-slug (eib-plain ctx arg)))))
   ((equal name "fnref") (list (list 'fn (string-to-number arg))))
   (t (eib-die "unknown command @%s" name))))

(defun eib-extract-footnotes (ctx lines)
  "Move each @footnote{...} body into CTX's footnotes; leave @fnref{N}."
  (let ((text (string-join lines "\n")) (out "") k)
    (while (setq k (string-search "@footnote{" text))
      (let* ((j (+ k (length "@footnote")))
             (e (eib-matching-brace text j)))
        (setf (eib-ctx-footnotes ctx)
              (append (eib-ctx-footnotes ctx) (list (substring text (1+ j) e))))
        (setq out (concat out (substring text 0 k)
                          (format "@fnref{%d}" (length (eib-ctx-footnotes ctx))))
              text (substring text (1+ e)))))
    (split-string (concat out text) "\n")))

(defun eib-resolve (pieces)
  (let ((out "") (rest pieces))
    (while rest
      (let ((p (car rest)))
        (cond
         ((stringp p) (setq out (concat out p)))
         ((eq (car p) 'fn) (setq out (concat out (format "[fn:%d]" (nth 1 p)))))
         (t
          (let ((kind (nth 1 p)) (text (nth 2 p)))
            (unless (equal text "")
              (let* ((q (cadr rest))
                     (nxt (cond ((null (cdr rest)) nil)
                                ((stringp q) (eib-at q 0))
                                (t ?\[)))
                     (prev (eib-at out (1- (length out))))
                     (marker (if (eq kind 'verbatim)
                                 (cond ((not (string-search "=" text)) "=")
                                       ((not (string-search "~" text)) "~"))
                               (if (eq kind 'italic) "/" "*")))
                     (ok (and marker (equal (eib-strip text) text)
                              (<= (cl-count ?\n text) 1)
                              (or (null prev) (eib-in prev eib-pre))
                              (or (null nxt) (eib-in nxt eib-post)))))
                (setq out (concat out (cond (ok (concat marker text marker))
                                            ((eq kind 'verbatim) (concat "‘" text "’"))
                                            (t text))))))))))
      (setq rest (cdr rest)))
    out))

(defun eib-escape-line (line)
  (if (string-match "\\`\\(\\*+\\([ \t\n\r\f\v]\\|\\'\\)\\|#\\+\\|:\\([ \t\n\r\f\v]\\|\\'\\)\\||\\|[-+]\\([ \t\n\r\f\v]\\|\\'\\)\\|[0-9]+[.)]\\([ \t\n\r\f\v]\\|\\'\\)\\)" line)
      (concat eib-zwsp line)
    line))

(defun eib-escape-block-line (line)
  (if (string-match "\\`\\([ \t]*\\)\\(,*\\(?:\\*\\|#\\+\\)\\)" line)
      (concat (match-string 1 line) "," (substring line (match-beginning 2)))
    line))

;;;; Stage B

(cl-defstruct eib-node name cmd title body file)

(defun eib-split-nodes (lines)
  (let (nodes cur pending)
    (dolist (line lines)
      (let ((s (eib-strip line)))
        (if (string-match "\\`@\\([a-zA-Z]+\\)[ \t\n\r\f\v]*\\(.*\\)\\'" s)
            (let ((cmd (match-string 1 s)) (rest (match-string 2 s)))
              (cond ((equal cmd "node")
                     (setq pending (eib-strip (car (split-string rest ",")))))
                    ((assoc cmd eib-level)
                     (setq cur (make-eib-node :name pending :cmd cmd :title rest))
                     (push cur nodes)
                     (setq pending nil))
                    (cur (push line (eib-node-body cur)))))
          (when cur (push line (eib-node-body cur))))))
    (dolist (nd nodes) (setf (eib-node-body nd) (nreverse (eib-node-body nd))))
    (nreverse nodes)))

(defun eib-expand-value (name flags)
  (replace-regexp-in-string "@value{\\([^}]*\\)}"
                            (lambda (m) (gethash (match-string 1 m) flags))
                            name t t))

(defconst eib-file-of
  '(("Preface" . "00-preface.org") ("Conclusion" . "18-conclusion.org")
    ("the-the" . "a-the-the.org") ("Kill Ring" . "b-kill-ring.org")
    ("Full Graph" . "c-full-graph.org")
    ("Free Software and Free Manuals" . "d-free-software.org")
    ("GNU Free Documentation License" . "gfdl.org")))
(defconst eib-course-of '(("a-the-the.org" . 18) ("c-full-graph.org" . 19)))
(defconst eib-appendix-letter
  '(("a-the-the.org" . "A") ("b-kill-ring.org" . "B")
    ("c-full-graph.org" . "C") ("d-free-software.org" . "D")))

(defun eib-course-files ()
  (sort (directory-files eib-course nil "\\`[0-9][0-9]-.*\\.org\\'") #'string<))

(defun eib-level-of (nd) (cdr (assoc (eib-node-cmd nd) eib-level)))

(defun eib-assign-files (nodes)
  "Give every node a file; return the ordered list of files."
  (let ((chapter-files (cl-remove-if-not (lambda (f) (<= (string-to-number (substring f 0 2)) 17))
                                         (eib-course-files)))
        files current (chapter 0))
    (dolist (nd nodes)
      (when (= (eib-level-of nd) 0)
        (let ((name (eib-node-name nd)))
          (setq current
                (cond ((member name '("Top" "Index" "About the Author"))
                       (if (equal name "Index") nil "index.org"))
                      ((and (equal (eib-node-cmd nd) "chapter") (not (equal name "Conclusion")))
                       (prog1 (nth chapter chapter-files) (setq chapter (1+ chapter))))
                      (t (cdr (assoc name eib-file-of)))))
          (when (and current (not (member current files)) (not (equal current "index.org")))
            (setq files (append files (list current))))))
      (setf (eib-node-file nd) current))
    files))

;;;; Bodies

(cl-defstruct eib-body ctx (out nil) (chunk nil) (frames nil) (pending nil))
(cl-defstruct eib-frame kind base cont fmt n)

(defun eib-indent (b)
  (if (eib-body-frames b) (eib-frame-cont (car (eib-body-frames b))) ""))

(defun eib-emit (b line) (push line (eib-body-out b)))

(defun eib-flush (b)
  (when (eib-body-chunk b)
    (let ((text (eib-resolve (eib-parse (eib-body-ctx b)
                                        (string-join (reverse (eib-body-chunk b)) "\n")
                                        'text))))
      (setf (eib-body-chunk b) nil)
      (dolist (line (split-string text "\n"))
        (setq line (eib-escape-line (eib-strip line)))
        (cond ((eib-body-pending b)
               (eib-emit b (concat (eib-body-pending b) line))
               (setf (eib-body-pending b) nil))
              ((equal line "") (eib-emit b ""))
              (t (eib-emit b (concat (eib-indent b) line))))))))

(defun eib-flush-pending (b)
  (eib-flush b)
  (when (eib-body-pending b)
    (eib-emit b (eib-rstrip (eib-body-pending b)))
    (setf (eib-body-pending b) nil)))

(defun eib-block (b kind lines)
  "An example, lisp or display block."
  (eib-flush-pending b)
  (let ((ind (eib-indent b)) body begin end)
    (if (eq kind 'display)
        (setq body (split-string (eib-resolve (eib-parse (eib-body-ctx b)
                                                         (string-join (mapcar #'eib-strip lines) "\n")
                                                         'text))
                                 "\n")
              begin "#+begin_verse" end "#+end_verse")
      (let* ((kept (mapcar (lambda (l)
                             (let ((s (eib-strip l)))
                               (if (string-prefix-p "@exdent " s) (substring s (length "@exdent ")) l)))
                           lines))
             (text (eib-resolve (eib-parse (eib-body-ctx b) (string-join kept "\n") 'example))))
        (setq body (split-string text "\n"))
        (if (eib-lisp-ok text)
            (setq begin "#+begin_src emacs-lisp" end "#+end_src")
          (setq begin "#+begin_example" end "#+end_example"))))
    (while (and body (equal (eib-strip (car body)) "")) (setq body (cdr body)))
    (setq body (reverse body))
    (while (and body (equal (eib-strip (car body)) "")) (setq body (cdr body)))
    (setq body (nreverse body))
    (eib-emit b (concat ind begin))
    (dolist (l body)
      (eib-emit b (if (equal (eib-strip l) "") "" (concat ind (eib-escape-block-line l)))))
    (eib-emit b (concat ind end))))

(defun eib-item (b rest extra-terms)
  (eib-flush-pending b)
  (let* ((fr (car (eib-body-frames b)))
         (kind (eib-frame-kind fr))
         prefix)
    (cond
     ((equal kind "itemize") (setq prefix "- "))
     ((equal kind "enumerate")
      (let ((n (eib-frame-n fr)))
        (setq prefix (concat (if (numberp n) (number-to-string n) n) ". "))
        (setf (eib-frame-n fr) (if (numberp n) (1+ n) (string (1+ (aref n 0)))))))
     (t
      (let ((fmt (eib-frame-fmt fr)))
        (setq prefix (concat "- "
                             (string-join
                              (mapcar (lambda (term)
                                        (let ((src (if (and fmt (not (equal fmt "")) (not (equal fmt "asis")))
                                                       (format "@%s{%s}" fmt term)
                                                     term)))
                                          (eib-resolve (eib-parse (eib-body-ctx b) src 'text))))
                                      (cons rest extra-terms))
                              ", ")
                             " :: ")
              rest ""))))
    (setf (eib-frame-cont fr) (concat (eib-frame-base fr)
                                      (if (equal kind "table") "  " (make-string (length prefix) ?\s))))
    (setf (eib-body-pending b) (concat (eib-frame-base fr) prefix))
    (unless (equal rest "") (push rest (eib-body-chunk b)))))

(defun eib-chunk-balanced (b)
  (let ((text (replace-regexp-in-string "@." "" (string-join (reverse (eib-body-chunk b)) "\n"))))
    (= (cl-count ?{ text) (cl-count ?} text))))

(defun eib-run (b lines)
  (let* ((v (vconcat lines)) (n (length v)) (i 0))
    (while (< i n)
      (let* ((line (aref v i))
             (s (eib-strip line))
             (m (string-match "\\`@\\([a-zA-Z]+\\)[ \t\n\r\f\v]*\\(.*\\)\\'" s))
             (cmd (and m (match-string 1 s)))
             (arg (if m (eib-strip (match-string 2 s)) "")))
        (cond
         ((and (equal s "") (eib-chunk-balanced b))
          (eib-flush b) (eib-emit b "") (setq i (1+ i)))
         ((equal cmd "menu")
          (while (not (string-prefix-p "@end menu" (eib-strip (aref v i)))) (setq i (1+ i)))
          (setq i (1+ i)))
         ((member cmd '("smallexample" "example" "lisp" "display" "verbatim"))
          (unless (eib-chunk-balanced b) (eib-die "block @%s inside braces" cmd))
          (let ((j (1+ i)))
            (while (not (string-prefix-p (concat "@end " cmd) (eib-strip (aref v j)))) (setq j (1+ j)))
            (eib-block b (if (equal cmd "display") 'display 'example)
                       (append (cl-subseq v (1+ i) j) nil))
            (setq i (1+ j))))
         ((equal cmd "quotation")
          (eib-flush-pending b) (eib-emit b (concat (eib-indent b) "#+begin_quote")) (setq i (1+ i)))
         ((member cmd '("itemize" "enumerate" "table"))
          (eib-flush-pending b)
          (let* ((base (eib-indent b))
                 (fr (make-eib-frame :kind cmd :base base :cont base :fmt nil :n 1)))
            (when (and (equal cmd "enumerate") (not (equal arg "")))
              (setf (eib-frame-n fr) (if (string-match "\\`[0-9]+\\'" arg) (string-to-number arg) arg)))
            (when (equal cmd "table")
              (setf (eib-frame-fmt fr) (string-trim-left arg "@+")))
            (push fr (eib-body-frames b)))
          (setq i (1+ i)))
         ((member cmd '("item" "itemx"))
          (let ((extra nil) (j (1+ i)))
            (while (and (equal cmd "item") (< j n)
                        (string-prefix-p "@itemx" (eib-strip (aref v j))))
              (push (eib-strip (substring (eib-strip (aref v j)) (length "@itemx"))) extra)
              (setq j (1+ j)))
            (eib-item b arg (nreverse extra))
            (setq i j)))
         ((and (equal cmd "end") (member arg '("itemize" "enumerate" "table")))
          (eib-flush-pending b) (pop (eib-body-frames b)) (setq i (1+ i)))
         ((and (equal cmd "end") (equal arg "quotation"))
          (eib-flush-pending b) (eib-emit b (concat (eib-indent b) "#+end_quote")) (setq i (1+ i)))
         ((equal cmd "subsubheading")
          (eib-flush-pending b)
          (eib-emit b (concat "*" (eib-resolve (eib-parse (eib-body-ctx b) arg 'code)) "*"))
          (setq i (1+ i)))
         ((member cmd '("center" "exdent"))
          (push arg (eib-body-chunk b)) (setq i (1+ i)))
         (t (push line (eib-body-chunk b)) (setq i (1+ i))))))
    (eib-flush-pending b)
    (reverse (eib-body-out b))))

(defun eib-run-body (ctx lines) (eib-run (make-eib-body :ctx ctx) lines))

(defun eib-lisp-ok (text)
  "True when TEXT reads as Lisp code worth a src block (see the .py)."
  (catch 'no
    (dolist (bad '("…" "⇒" "error→" "∗" "↦" "⊣"))
      (when (string-search bad text) (throw 'no nil)))
    (let ((i 0) (n (length text)) (depth nil) (data 0) (prefixed nil)
          (delim " \t\n()[]\";'`,"))
      (while (< i n)
        (let ((c (aref text i)) (start i) (datum t))
          (cond
           ((eib-in c " \t\n") (setq i (1+ i) datum nil))
           ((eq c ?\;)
            (while (and (< i n) (not (eq (aref text i) ?\n))) (setq i (1+ i)))
            (setq datum nil))
           ((eib-in c "'`") (setq prefixed t i (1+ i) datum nil))
           ((eq c ?,)
            (setq prefixed t i (+ i (if (eq (eib-at text (1+ i)) ?@) 2 1)) datum nil))
           ((and (eq c ?#) (eq (eib-at text (1+ i)) ?'))
            (setq prefixed t i (+ i 2) datum nil))
           ((eib-in c "([")
            (unless depth (setq data (1+ data)))
            (push (if (eq c ?\() ?\) ?\]) depth)
            (setq prefixed nil i (1+ i) datum nil))
           ((eib-in c ")]")
            (unless (and depth (eq (pop depth) c)) (throw 'no nil))
            (setq i (1+ i) datum nil))
           ((eq c ?\")
            (setq i (1+ i))
            (while (and (< i n) (not (eq (aref text i) ?\")))
              (setq i (+ i (if (eq (aref text i) ?\\) 2 1))))
            (when (>= i n) (throw 'no nil))
            (setq i (1+ i)))
           ((eq c ??)
            (setq i (+ i (if (eq (eib-at text (1+ i)) ?\\) 3 2))))
           (t
            (while (and (< i n) (not (eib-in (aref text i) delim)))
              (setq i (+ i (if (eq (aref text i) ?\\) 2 1))))
            (let* ((tok (eib-sub text start i))
                   (dot (and (string-prefix-p "." tok) (not (string-match "\\`\\.[0-9]" tok)))))
              (when (and dot (or (null depth) (not (eq (car depth) ?\))))) (throw 'no nil))
              (when (string-match "[A-Z][A-Z]" tok) (throw 'no nil)))))
          (when datum
            (unless depth
              (setq data (1+ data))
              (unless prefixed
                (let* ((p (cl-position ?\n text :end start :from-end t))
                       (ls (if p (1+ p) 0))
                       (le (or (cl-position ?\n text :start start) n)))
                  (unless (equal (eib-strip (car (split-string (substring text ls le) ";")))
                                 (eib-sub text start i))
                    (throw 'no nil)))))
            (setq prefixed nil))))
      (and (null depth) (> data 0)))))

;;;; Files

(defun eib-heading-title (ctx title) (eib-resolve (eib-parse ctx title 'text)))

(defun eib-chapter-title (nd file ctx)
  (let ((tt (eib-heading-title ctx (eib-node-title nd))))
    (cond ((and (string-match "\\`[0-9][0-9]-" file) (not (equal file "00-preface.org")))
           (format "%d. %s" (string-to-number (substring file 0 2)) tt))
          ((assoc file eib-appendix-letter)
           (format "Appendix %s: %s" (cdr (assoc file eib-appendix-letter)) tt))
          (t tt))))

(defun eib-exercises-for (file)
  (let ((num (if (string-match "\\`[0-9][0-9]-" file)
                 (string-to-number (substring file 0 2))
               (cdr (assoc file eib-course-of)))))
    (if (or (null num) (= num 0) (> num 19) (equal file "18-conclusion.org"))
        nil
      (let* ((cf (car (cl-remove-if-not (lambda (f) (= (string-to-number (substring f 0 2)) num))
                                        (eib-course-files))))
             (lines (with-temp-buffer
                      (let ((coding-system-for-read 'utf-8))
                        (insert-file-contents (expand-file-name cf eib-course)))
                      (split-string (string-trim-right (buffer-string) "\n+") "\n")))
             (start (cl-position "* Exercises" lines :test #'equal)))
        (append (list "* Checked exercises"
                      (format "These come from the short course, [[file:../elisp-intro-exercise/%s][%s]];" cf cf)
                      "section numbers in them refer to it.  Passing one here counts there too.")
                (nthcdr (1+ start) lines))))))

(defun eib-write-file (path lines)
  (let (text (blank nil))
    (dolist (l lines)
      (setq l (eib-rstrip l))
      (if (equal l "")
          (unless (or blank (null text))
            (setq blank t)
            (push l text))
        (setq blank nil)
        (push l text)))
    (while (and text (equal (car text) "")) (setq text (cdr text)))
    (let ((coding-system-for-write 'utf-8-unix))
      (with-temp-file path
        (insert (string-join (nreverse text) "\n") "\n")))))

(defun eib-convert-file (book file nds)
  (let* ((ctx (make-eib-ctx :book book :file file))
         (first (car nds))
         (acc nil))
    (cl-flet ((add (&rest ls) (dolist (l ls) (push l acc))))
      (add (concat "#+TITLE: " (eib-chapter-title first file ctx)) "#+STARTUP: content" eib-setup ""
           (format "Part of /%s/; see [[file:index.org][index.org]] for the copyright and licence." eib-title)
           (format "In Info: [[info:eintr#%s][%s]]." (eib-node-name first) (eib-node-name first)) "")
      (let ((k 0))
        (dolist (nd nds)
          (when (> k 0)
            (add "" (concat (make-string (eib-level-of nd) ?*) " " (eib-heading-title ctx (eib-node-title nd))))
            (when (eib-node-name nd)
              (add ":PROPERTIES:" (concat ":CUSTOM_ID: " (eib-slug (eib-node-name nd))) ":END:"))
            (add ""))
          (apply #'add (eib-run-body ctx (eib-extract-footnotes ctx (eib-node-body nd))))
          (setq k (1+ k))))
      (let ((ex (eib-exercises-for file)))
        (when ex (add "") (apply #'add ex)))
      (when (eib-ctx-footnotes ctx)
        (add "" "* Footnotes")
        (let ((n 0))
          (while (< n (length (eib-ctx-footnotes ctx)))
            (let ((body (eib-run-body ctx (split-string (nth n (eib-ctx-footnotes ctx)) "\n"))))
              (while (and body (equal (car body) "")) (setq body (cdr body)))
              (setq body (if body
                             (cons (format "[fn:%d] %s" (1+ n) (car body)) (cdr body))
                           (list (format "[fn:%d]" (1+ n)))))
              (add "")
              (apply #'add body))
            (setq n (1+ n))))))
    (nreverse acc)))

(defun eib-index-file (book files titles copying about)
  (let ((ctx (make-eib-ctx :book book :file "index.org")))
    (prog1
        (append
         (list (concat "#+TITLE: " eib-title) "#+STARTUP: showall" eib-setup ""
               "/An Introduction to Programming in Emacs Lisp/, by Robert J. Chassell,"
               "as an Org document: the whole text of the book, with its examples"
               "as source blocks you can run, and checked exercises at the end of"
               "each chapter.  The original is in Info: [[info:eintr#Top][Emacs Lisp Intro]]." ""
               "* How to use this edition"
               "- =C-c C-c= in a source block runs it; =C-x C-e= after an expression"
               "  evaluates just that expression, the way the book describes.  Not"
               "  every block is meant to run on its own: some are fragments of a"
               "  larger function, shown for reading."
               "- Each chapter ends with /Checked exercises/, shared with the short"
               "  course in [[file:../elisp-intro-exercise/index.org][elisp-intro-exercise/]]: write your code in the =ex-N.M="
               "  block, then run the check block under it.  Answers are in the"
               "  folded =Answers= heading.  Progress is shared between the two."
               "- This folder is generated from the book's Texinfo source by"
               "  =build/build-elisp-intro-book.el= (or =.py=).  Edits here are lost"
               "  when it is rebuilt; =git checkout elisp-intro-book= undoes them." ""
               "* Contents")
         (mapcar (lambda (f) (format "- [[file:%s][%s]]" f (gethash f titles))) files)
         (list "" "* Progress" "#+begin_src emacs-lisp" "(ei-progress)" "#+end_src" ""
               "* Copyright and licence")
         (eib-run-body ctx copying)
         (list ""
               "This edition is a /Modified Version/ of the book, as the GNU Free"
               "Documentation License defines it, published under the same license"
               "(version 1.3 or any later version; see [[file:gfdl.org][gfdl.org]]).  Copyright © 2026"
               "the emacs-exercise project, for the modifications: the conversion to"
               "Org and the checked exercises, which are part of this Modified"
               "Version.  It has no Invariant Sections; the Front-Cover Text is"
               "“A GNU Manual” and the Back-Cover Text is as in (a) above.  The"
               "original is distributed with GNU Emacs and at"
               "[[https://www.gnu.org/software/emacs/manual/eintr.html]]." ""
               "* History"
               (format "- 2026: /%s/, published by the emacs-exercise" eib-title)
               "  project.  Converted to Org from the Texinfo source of the GNU Emacs"
               "  31.0.50 development tree (commit 4047072c7d8); examples made into"
               "  runnable source blocks; checked exercises added at the end of each"
               "  chapter.  Author of the original: Robert J. Chassell." ""
               "* About the Author")
         (eib-run-body ctx about))
      (when (eib-ctx-footnotes ctx) (eib-die "footnote in index material")))))

(defun eib-build (outdir)
  (let ((flags (make-hash-table :test 'equal))
        (out (list nil)) (copying (list nil))
        (state (list (list :stack nil :copying nil))))
    (eib-preprocess "emacs-lisp-intro.texi" flags out copying state)
    (let* ((nodes (eib-split-nodes (nreverse (car out))))
           (copying (nreverse (car copying))))
      (dolist (nd nodes)
        (when (eib-node-name nd)
          (setf (eib-node-name nd) (eib-expand-value (eib-node-name nd) flags))))
      (let* ((files (eib-assign-files nodes))
             (book (list :flags flags :nodes (make-hash-table :test 'equal)
                         :anchors (make-hash-table :test 'equal)))
             (titles (make-hash-table :test 'equal)))
        (dolist (nd nodes)
          (when (and (eib-node-name nd) (eib-node-file nd))
            (puthash (eib-node-name nd)
                     (cons (eib-node-file nd)
                           (if (= (eib-level-of nd) 0) nil (eib-slug (eib-node-name nd))))
                     (plist-get book :nodes))
            (dolist (l (eib-node-body nd))
              (let ((start 0))
                (while (string-match "@anchor{\\([^}]*\\)}" l start)
                  (puthash (match-string 1 l) (cons (eib-node-file nd) (eib-slug (match-string 1 l)))
                           (plist-get book :anchors))
                  (setq start (match-end 0)))))))
        (puthash "Index" (cons "index.org" nil) (plist-get book :nodes))
        (make-directory outdir t)
        (dolist (f files)
          (let* ((nds (cl-remove-if-not (lambda (nd) (equal (eib-node-file nd) f)) nodes))
                 (lines (eib-convert-file book f nds)))
            (puthash f (substring (car lines) (length "#+TITLE: ")) titles)
            (eib-write-file (expand-file-name f outdir) lines)))
        (let ((about (eib-node-body (cl-find "About the Author" nodes :key #'eib-node-name :test #'equal))))
          (eib-write-file (expand-file-name "index.org" outdir)
                          (eib-index-file book files titles copying about)))))))

(when noninteractive
  (eib-build (if command-line-args-left
                 (expand-file-name (car command-line-args-left))
               (expand-file-name "elisp-intro-book" eib-root)))
  (setq command-line-args-left nil))

;;; build-elisp-intro-book.el ends here
