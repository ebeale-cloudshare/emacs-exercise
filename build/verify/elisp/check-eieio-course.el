;;; check-eieio-course.el --- verify the EIEIO course, eieio-exercise/  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of eieio-exercise/.  The checks themselves
;; are in check-course-common.el.

(defvar cc-course "eieio")
(defvar cc-book "eieio-book")
(defvar cc-info "eieio")

(load (expand-file-name "check-course-common.el" (file-name-directory load-file-name)) nil t)

;;; check-eieio-course.el ends here
