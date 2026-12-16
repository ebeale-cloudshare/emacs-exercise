;;; build-info.el --- build ../info-nav-exercise.info from info-nav-exercise.src  -*- lexical-binding: t -*-

;; Usage, from the project root:
;;
;;   emacs --batch -Q -l build/build-info.el [SOURCE [OUTPUT]]
;;
;; or inside Emacs: M-x load-file RET build/build-info.el RET, then
;; M-x build-info.  The output is byte-identical to build-info.py's.
;;
;; Source format:
;;   * Text before the first @@NODE line is the file preamble.
;;   * "@@NODE Name|Next: X|Prev: Y|Up: Z" starts a node.  The pointers are
;;     optional and are written into the node header in the order given.
;;   * "@@INDEXCOOKIE" marks an index node (so `i' and `I' work).
;;   * Use plain ASCII.  Do not write the word Note with a leading
;;     asterisk in prose: Info would turn it into a cross reference.
;;
;; This adds the node separators and a tag table.  It checks that every
;; pointer, menu entry, cross reference and index entry names a node that
;; exists.  If any does not, it lists every problem and writes nothing.

(require 'cl-lib)
(require 'subr-x)

(defconst build-info-dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defconst build-info-default-source
  (expand-file-name "info-nav-exercise.src" build-info-dir))

(defconst build-info-default-output
  (expand-file-name "../info-nav-exercise.info" build-info-dir))

(defconst build-info-file-name "info-nav-exercise.info"
  "The name written into every node header.")

(defconst build-info--ws "[ \t\n\r\f\v]+")

(defun build-info--parse (lines)
  "Split LINES into (PREAMBLE . NODES); each node is (NAME POINTERS BODY-LINES)."
  (let (preamble nodes)
    (dolist (ln lines)
      (cond ((string-prefix-p "@@NODE " ln)
             (let ((f (split-string (substring ln 7) "|")))
               (push (list (car f) (cdr f) nil) nodes)))
            (nodes (push ln (nth 2 (car nodes))))
            (t (push ln preamble))))
    (cons (nreverse preamble)
          (mapcar (lambda (n) (list (nth 0 n) (nth 1 n) (nreverse (nth 2 n))))
                  (nreverse nodes)))))

(defun build-info--block (lines)
  "LINES joined, trailing newlines trimmed, ending in one blank line."
  (concat (string-trim-right (string-join lines "\n") "\n+") "\n\n"))

(defun build-info--problems (text names nodes)
  "Every reference in TEXT or NODES' pointers that names no node in NAMES."
  (let ((case-fold-search nil) problems)
    (cl-flet ((need (what target)
                (unless (member target names)
                  (push (format "%s names unknown node %S" what target) problems)))
              (each (re fn)
                (let ((start 0))
                  (while (string-match re text start)
                    (setq start (match-end 0))
                    (funcall fn)))))
      (let ((seen nil))
        (dolist (n names)
          (when (member n seen) (push (format "node %S is defined twice" n) problems))
          (push n seen)))
      (pcase-dolist (`(,name ,ptrs ,_) nodes)
        (dolist (pt ptrs)
          (let ((target (cadr (split-string pt ": "))))
            (unless (equal target "(dir)")
              (need (format "node %S: pointer %S" name pt) target)))))
      ;; *Note Node::
      (each (concat "\\*[Nn]ote" build-info--ws "\\([^:]+\\)::")
            (lambda () (need "cross reference"
                             (string-replace "\n" " " (match-string 1 text)))))
      ;; *Note label: Node.
      (each (concat "\\*[Nn]ote" build-info--ws "[^:]+:" build-info--ws "\\([^.]+\\)\\.")
            (lambda () (need "cross reference"
                             (string-replace "\n" " " (match-string 1 text)))))
      ;; * Node::            (menu entry)
      (each "^\\* \\([^:]+\\)::"
            (lambda () (need "menu entry" (match-string 1 text))))
      ;; * label: Node.      (menu or index entry)
      (each "^\\* \\([^:\n]+\\):[ \t]+\\([^.\n]+\\)\\.$"
            (lambda () (unless (equal (match-string 1 text) "Menu")
                         (need "menu or index entry" (match-string 2 text))))))
    (nreverse problems)))

(defun build-info--render (preamble nodes)
  "The finished Info file as a string."
  (let ((buf (build-info--block preamble))
        tags)
    (pcase-dolist (`(,name ,ptrs ,body) nodes)
      ;; The file is plain ASCII, so characters and bytes count the same.
      (push (cons name (length buf)) tags)
      (setq buf (concat buf "\x1f\n"
                        (format "File: %s,  Node: %s" build-info-file-name name)
                        (mapconcat (lambda (p) (concat ",  " p)) ptrs "")
                        "\n\n"
                        (string-replace "@@INDEXCOOKIE" "\0\b[index\0\b]"
                                        (build-info--block body)))))
    (concat buf "\x1f\nTag Table:\n"
            (mapconcat (lambda (tag) (format "Node: %s\x7f%d\n" (car tag) (cdr tag)))
                       (nreverse tags) "")
            "\x1f\nEnd Tag Table\n")))

(defun build-info (&optional source output)
  "Build OUTPUT (the Info file) from SOURCE.  Signal an error on any problem."
  (interactive)
  (let* ((source (expand-file-name (or source build-info-default-source)))
         (output (expand-file-name (or output build-info-default-output)))
         (text (with-temp-buffer
                 (let ((coding-system-for-read 'utf-8))
                   (insert-file-contents source))
                 (buffer-string)))
         (parsed (build-info--parse (split-string text "\n")))
         (nodes (cdr parsed))
         (names (mapcar #'car nodes))
         (problems (build-info--problems text names nodes))
         (result (build-info--render (car parsed) nodes)))
    (when (string-match-p "[^\0-\x7f]" result)
      (push (format "non-ASCII text at line %d of the source"
                    (1+ (cl-count ?\n (substring text 0 (string-match "[^\0-\x7f]" text)))))
            problems))
    (when problems
      (error "%s: %d problem%s, nothing written:\n  %s" source (length problems)
             (if (cdr problems) "s" "") (string-join problems "\n  ")))
    (let ((coding-system-for-write 'no-conversion))
      (write-region result nil output nil 'quiet))
    (message "ok %d nodes" (length nodes))
    (length nodes)))

;; Loaded with -l from the command line: take the remaining arguments as
;; SOURCE and OUTPUT, build, and exit 0 on success or 1 on a problem.
(when noninteractive
  (let ((args command-line-args-left))
    (setq command-line-args-left nil)
    (kill-emacs
     (condition-case err
         (progn (princ (format "ok %d nodes\n"
                               (let ((inhibit-message t))
                                 (build-info (nth 0 args) (nth 1 args)))))
                0)
       (error (princ (format "%s\n" (error-message-string err))) 1)))))

;;; build-info.el ends here
