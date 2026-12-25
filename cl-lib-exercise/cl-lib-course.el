;;; cl-lib-course.el --- set up the CL-Lib course  -*- lexical-binding: t -*-

;; Every chapter's #+PROPERTY line loads this file through the
;; :course-setup header argument.  The machinery is in
;; ../course-lib/course.el; the checks are in checks/NN.el.

(defvar cl-lib-course-dir (file-name-directory (or load-file-name buffer-file-name))
  "The folder of the CL-Lib course.")

(load (expand-file-name "../course-lib/course.el" cl-lib-course-dir) nil t)
(course-define "cl-lib" cl-lib-course-dir)

(provide 'cl-lib-course)

;;; cl-lib-course.el ends here
