;;; build-cl-lib-book.el --- build cl-lib-book/, the Org edition of the CL-Lib manual  -*- lexical-binding: t -*-

;; The work is done by misc-manual-book.el; build-cl-lib-book.py (with
;; misc_manual_book.py) must produce byte-identical files.
;;
;; Usage: emacs --batch -Q -l build/build-cl-lib-book.el [OUTPUT-DIR]

(load (expand-file-name "misc-manual-book.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)
(mmb-main "cl-lib-book")

;;; build-cl-lib-book.el ends here
