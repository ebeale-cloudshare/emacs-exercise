;;; check-cl-lib-course.el --- verify the CL-Lib course, cl-lib-exercise/  -*- lexical-binding: t -*-

;; VERIFY_FILE is a scratch copy of cl-lib-exercise/.  The checks themselves
;; are in check-course-common.el.

(defvar cc-course "cl-lib")
(defvar cc-book "cl-lib-book")
(defvar cc-info "cl")

(load (expand-file-name "check-course-common.el" (file-name-directory load-file-name)) nil t)

;;; check-cl-lib-course.el ends here
