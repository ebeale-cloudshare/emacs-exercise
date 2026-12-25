;;; check-cl-lib-book.el --- verify cl-lib-book/, the Org edition of the CL-Lib manual  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of cl-lib-book/.  The checks themselves are
;; in check-misc-manual-book.el.

(defvar mmb-book "cl-lib-book")
(defvar mmb-info "cl")
(defvar mmb-texi "cl.texi")
(defvar mmb-author "Dave Gillespie")
(defvar mmb-defs 176
  "How many definitions the source has, outside @ignore: a changed source
changes this.")

(load (expand-file-name "check-misc-manual-book.el" (file-name-directory load-file-name)) nil t)

;;; check-cl-lib-book.el ends here
