;;; check-ert-course.el --- verify the ERT course, ert-exercise/  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of ert-exercise/.  The checks themselves
;; are in check-course-common.el.

(defvar cc-course "ert")
(defvar cc-book "ert-book")
(defvar cc-info "ert")

(load (expand-file-name "check-course-common.el" (file-name-directory load-file-name)) nil t)

;;; check-ert-course.el ends here
