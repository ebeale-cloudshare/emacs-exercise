;;; config-env.el --- load the parts of your config the config exercises use  -*- lexical-binding: t -*-

;; The config-based exercises (config golf, window golf, Org workflow,
;; Magit) are played in your own Emacs.  Their checks run in a batch or
;; terminal Emacs started with -Q, then load this file, which:
;;
;;  1. puts every package elpaca built on `load-path' and loads its
;;     autoloads, as elpaca does at startup;
;;  2. evaluates the emacs-lisp blocks under the headings in
;;     `config-env-headings', read from your real config.org.
;;
;; So the checks use your actual bindings and settings, and fail if a
;; change to config.org breaks an exercise.  Sections with side effects
;; outside the test (desktop, server, D-Bus, theme, Sly, the browser) are
;; never evaluated; the few settings the exercises need from them are set
;; in `config-env--extras'.
;;
;; Environment variables:
;;   EXERCISE_CONFIG    config.org to read  (default ~/.emacs.d/config.org)
;;   EXERCISE_PACKAGES  elpaca builds dir   (default ~/.emacs.d/elpaca/builds/)
;;
;; When either is missing, `config-env-available-p' is nil and the checks
;; that need it report SKIP.

(require 'cl-lib)
(require 'subr-x)

(defconst config-env-file
  (expand-file-name (or (getenv "EXERCISE_CONFIG") "~/.emacs.d/config.org")))

(defconst config-env-packages
  (file-name-as-directory
   (expand-file-name (or (getenv "EXERCISE_PACKAGES") "~/.emacs.d/elpaca/builds/"))))

(defconst config-env-headings
  '("Enabled commands" "Editing defaults"
    "vertico" "vertico extensions" "orderless" "marginalia" "consult" "embark"
    "corfu (in-buffer completion)"
    "Hydras" "Windows" "Jump" "Org headings" "Minibuffer (ivy-hydra equivalent)"
    "Navigation" "Git and diff" "Org" "Buffer & Buffer Editing Utils")
  "Headings of config.org whose emacs-lisp blocks are evaluated, in order.")

(defun config-env--extras ()
  "Settings the exercises need from sections that are not evaluated whole."
  ;; From "Kill Ring" (its D-Bus clipboard mirror is left out).
  (setq kill-do-not-save-duplicates t)
  ;; From "Session: desktop, savehist, winner" (desktop and savehist are
  ;; left out: history would make completion order depend on past runs).
  (winner-mode 1))

(defun config-env-available-p ()
  (and (file-readable-p config-env-file) (file-directory-p config-env-packages)))

(defun config-env--use-packages (names)
  "Put every built package on `load-path'; load the autoloads of NAMES.
NAMES are the packages the evaluated config sections declare.  Other
installed packages stay unloaded, as elpaca leaves them."
  ;; Some autoloads use treesit variables; config.org requires treesit early.
  (require 'treesit nil t)
  (dolist (dir (directory-files config-env-packages t "\\`[^.]"))
    (when (file-directory-p dir)
      (add-to-list 'load-path dir)))
  (dolist (name names)
    (let ((al (expand-file-name (format "%s/%s-autoloads.el" name name) config-env-packages)))
      (when (file-exists-p al)
        (with-demoted-errors "config-env: %S" (load al nil t))))))

(defun config-env--declared (code)
  "Package names given to `use-package' in CODE."
  (let ((start 0) names)
    (while (string-match "(use-package[ \t\n]+\\([^ \t\n()]+\\)" code start)
      (push (match-string 1 code) names)
      (setq start (match-end 0)))
    names))

(defun config-env--blocks ()
  "Alist of heading -> concatenated emacs-lisp block text, from config.org."
  (with-temp-buffer
    (insert-file-contents config-env-file)
    (let ((case-fold-search t) (heading nil) out)
      (goto-char (point-min))
      (while (re-search-forward "^\\(\\*+ \\(.*?\\)\\(?:[ \t]+:[[:alnum:]_@#%:]+:\\)?[ \t]*\\)$\\|^[ \t]*#\\+begin_src[ \t]+emacs-lisp.*\n" nil t)
        (if (match-beginning 1)
            (setq heading (string-trim (match-string-no-properties 2)))
          (let ((b (point)))
            (re-search-forward "^[ \t]*#\\+end_src")
            (let ((cell (assoc heading out)))
              (if cell
                  (setcdr cell (concat (cdr cell) "\n" (buffer-substring-no-properties b (match-beginning 0))))
                (push (cons heading (buffer-substring-no-properties b (match-beginning 0))) out))))))
      (nreverse out))))

(defun config-env--eval-string (s heading)
  (with-temp-buffer
    (insert s)
    (goto-char (point-min))
    (let ((lexical-binding t))
      (condition-case err
          (while t
            (let ((form (read (current-buffer))))
              (condition-case err (eval form t)
                (error (message "config-env [%s]: %S" heading err)))))
        (end-of-file nil)
        (invalid-read-syntax (message "config-env [%s]: read error %S" heading err))))))

(defun config-env-load ()
  "Load the config subset.  Return the list of headings evaluated."
  (unless (config-env-available-p)
    (error "config.org or the elpaca builds dir is missing"))
  ;; elpaca's use-package keywords: install nothing, accept any :ensure.
  (require 'use-package)
  (setq use-package-ensure-function #'ignore
        use-package-always-ensure nil)
  (defun use-package-normalize/:ensure (_name _keyword _args) nil)
  ;; Nothing in the test may write to your ~/.emacs.d.
  ;; (New names that don't exist yet: some packages can't read an empty file.)
  (let ((tmp (make-temp-file "config-env-" t)))
    (setq savehist-file (expand-file-name "savehist" tmp)
          transient-history-file (expand-file-name "transient-history.el" tmp)
          transient-levels-file (expand-file-name "transient-levels.el" tmp)
          transient-values-file (expand-file-name "transient-values.el" tmp)
          recentf-save-file (expand-file-name "recentf" tmp)
          bookmark-default-file (expand-file-name "bookmarks" tmp)
          make-backup-files nil auto-save-default nil create-lockfiles nil
          ;; Don't native-compile packages into your eln-cache.
          native-comp-jit-compilation nil))
  ;; Sections read savehist's variables; config.org loads savehist in a
  ;; section left out here (see `config-env--extras').
  (require 'savehist)
  (let* ((blocks (config-env--blocks))
         (wanted (delq nil (mapcar (lambda (h) (cdr (assoc h blocks))) config-env-headings)))
         done)
    (config-env--use-packages (delete-dups (mapcan #'config-env--declared wanted)))
    (dolist (h config-env-headings)
      (let ((code (cdr (assoc h blocks))))
        (if (not code)
            (message "config-env: no heading %S in %s" h config-env-file)
          (config-env--eval-string code h)
          (push h done))))
    (config-env--extras)
    (nreverse done)))

(provide 'config-env)
;;; config-env.el ends here
