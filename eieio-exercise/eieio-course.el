;;; eieio-course.el --- set up the EIEIO course  -*- lexical-binding: t -*-

;; Every chapter's #+PROPERTY line loads this file through the
;; :course-setup header argument.  The machinery is in
;; ../course-lib/course.el; the checks are in checks/NN.el.

(defvar eieio-course-dir (file-name-directory (or load-file-name buffer-file-name))
  "The folder of the EIEIO course.")

(load (expand-file-name "../course-lib/course.el" eieio-course-dir) nil t)
(course-define "eieio" eieio-course-dir)

(provide 'eieio-course)

;;; eieio-course.el ends here
