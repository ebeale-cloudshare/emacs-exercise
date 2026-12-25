;;; check-eieio-book.el --- verify eieio-book/, the Org edition of the EIEIO manual  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of eieio-book/.  The checks themselves are
;; in check-misc-manual-book.el.

(defvar mmb-book "eieio-book")
(defvar mmb-info "eieio")
(defvar mmb-texi "eieio.texi")
(defvar mmb-author "Eric M. Ludlam")
(defvar mmb-defs 77
  "How many definitions the source has: a changed source changes this.")

(load (expand-file-name "check-misc-manual-book.el" (file-name-directory load-file-name)) nil t)

;;; check-eieio-book.el ends here
