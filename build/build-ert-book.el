;;; build-ert-book.el --- build ert-book/, the Org edition of the ERT manual  -*- lexical-binding: t -*-

;; The work is done by misc-manual-book.el; build-ert-book.py (with
;; misc_manual_book.py) must produce byte-identical files.
;;
;; Usage: emacs --batch -Q -l build/build-ert-book.el [OUTPUT-DIR]

(load (expand-file-name "misc-manual-book.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)
(mmb-main "ert-book")

;;; build-ert-book.el ends here
