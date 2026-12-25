;;; build-eieio-book.el --- build eieio-book/, the Org edition of the EIEIO manual  -*- lexical-binding: t -*-

;; The work is done by misc-manual-book.el; build-eieio-book.py (with
;; misc_manual_book.py) must produce byte-identical files.
;;
;; Usage: emacs --batch -Q -l build/build-eieio-book.el [OUTPUT-DIR]

(load (expand-file-name "misc-manual-book.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)
(mmb-main "eieio-book")

;;; build-eieio-book.el ends here
