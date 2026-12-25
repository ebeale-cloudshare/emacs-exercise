;;; check-ert-book.el --- verify ert-book/, the Org edition of the ERT manual  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of ert-book/.  The checks themselves are
;; in check-misc-manual-book.el.

(defvar mmb-book "ert-book")
(defvar mmb-info "ert")
(defvar mmb-texi "ert.texi")
(defvar mmb-author "Christian Ohler")
(defvar mmb-defs 0
  "How many definitions the source has: a changed source changes this.")

(load (expand-file-name "check-misc-manual-book.el" (file-name-directory load-file-name)) nil t)

;;; check-ert-book.el ends here
