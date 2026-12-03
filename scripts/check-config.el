;;; check-config.el --- Lightweight checks for this Emacs config -*- lexical-binding: t; -*-

;;; Commentary:
;; Lightweight batch integration check for this Emacs config (loads this
;; config against its local straight build cache).
;; Run with:
;;   emacs --batch -l scripts/check-config.el

;;; Code:

(require 'cl-lib)

(defconst check-config-root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Root directory of this Emacs configuration.")

(defvar check-config-errors nil
  "List of failure messages collected during checks.")

(defun check-config--fail (fmt &rest args)
  (let ((msg (apply #'format fmt args)))
    (push msg check-config-errors)
    (princ (format "FAIL: %s\n" msg))))

(defun check-config--quoted-symbol (form)
  "Extract symbol from 'SYM or #'SYM, else nil."
  (when (and (consp form)
             (memq (car form) '(quote function))
             (symbolp (cadr form))
             (null (cddr form)))
    (cadr form)))

(defun check-config--walk (form file features)
  "Walk FORM from FILE under enclosing FEATURES and validate calls."
  (when (proper-list-p form)
    (let ((head (car form)))
      (cond
       ((eq head 'quote) nil)
       ((eq head 'use-package)
        (let ((pkg (cadr form)))
          (dolist (sub (cddr form))
            (check-config--walk sub file (if (symbolp pkg) (cons pkg features) features)))))
       ((eq head 'with-eval-after-load)
        (let ((feat (check-config--quoted-symbol (cadr form))))
          (dolist (sub (cddr form))
            (check-config--walk sub file (if feat (cons feat features) features)))))
       ((eq head 'advice-add)
        (when-let* ((sym (check-config--quoted-symbol (cadr form))))
          (check-config--check-advice-target sym file features))
        (dolist (sub (cdr form))
          (check-config--walk sub file features)))
       ((eq head 'add-hook)
        (when-let* ((sym (check-config--quoted-symbol (cadr form))))
          (check-config--check-hook-target sym file features))
        (dolist (sub (cdr form))
          (check-config--walk sub file features)))
       (t
        (dolist (sub form)
          (check-config--walk sub file features)))))))

(defun check-config--ensure-symbol (sym pred features)
  "Require innermost FEATURES until (PRED SYM) becomes non-nil."
  (while (and features (not (funcall pred sym)))
    (ignore-errors (require (pop features) nil t))))

(defun check-config--check-advice-target (sym file features)
  (check-config--ensure-symbol sym #'fboundp features)
  (cond
   ((not (fboundp sym))
    (check-config--fail "%s: advice-add target `%s' is not fboundp" file sym))
   ((get sym 'byte-obsolete-info)
    (check-config--fail "%s: advice-add target `%s' is obsolete (%S)"
                        file sym (get sym 'byte-obsolete-info)))))

(defun check-config--check-hook-target (sym file features)
  (unless (string-match-p "-\\(hook\\|functions\\)\\'" (symbol-name sym))
    (check-config--ensure-symbol sym #'special-variable-p features)
    (unless (special-variable-p sym)
      (check-config--fail "%s: add-hook target `%s' does not end with -hook/-functions and is not a declared variable"
                          file sym))))

(defun check-config--scan-files ()
  (let ((files (append (list (expand-file-name "early-init.el" check-config-root)
                             (expand-file-name "init.el" check-config-root))
                       (sort (directory-files (expand-file-name "lisp" check-config-root)
                                              t "\\.el\\'")
                             #'string<))))
    (dolist (file files)
      (let ((rel (file-relative-name file check-config-root)))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (condition-case nil
              (while t
                (check-config--walk (read (current-buffer)) rel nil))
            (end-of-file nil)))))))

(defun check-config--smoke-modes ()
  (dolist (mode '(org-mode python-base-mode LaTeX-mode emacs-lisp-mode))
    (condition-case err
        (with-temp-buffer
          (funcall mode))
      (error
       (check-config--fail "cold-start mode `%s' failed: %S" mode err)))))

(defun check-config--regressions ()
  ;; 1. org-inherited-priority preserves point and inherits parent priority.
  (condition-case err
      (progn
        (require 'org)
        (require 'org-agenda)
        (with-temp-buffer
          (org-mode)
          (insert "* [#A] Parent\n** Child\n")
          (goto-char (point-max))
          (forward-line -1)
          (let ((before (point))
                (pri (org-get-priority (org-get-heading))))
            (unless (= before (point))
              (check-config--fail "org-inherited-priority moved point: %d -> %d" before (point)))
            (unless (= pri 2000)
              (check-config--fail "org-inherited-priority returned %S, expected 2000" pri)))))
    (error
     (check-config--fail "org-inherited-priority regression failed: %S" err)))

  ;; 2. org-babel-execute-src-block@before is installed and tolerates nil info.
  (condition-case err
      (progn
        (require 'ob)
        (unless (advice-member-p #'org-babel-execute-src-block@before
                                 'org-babel-execute-src-block)
          (check-config--fail "org-babel-execute-src-block@before is not advised on org-babel-execute-src-block"))
        (with-temp-buffer
          (org-mode)
          (org-babel-execute-src-block@before nil nil nil)))
    (error
     (check-config--fail "org-babel-execute-src-block@before failed on nil info: %S" err)))

  ;; 3. sudo-edit builds a usable TRAMP route with the original SSH hops.
  (condition-case err
      (progn
        (require 'tramp)
        (let* ((tramp-default-proxies-alist nil)
               (buffer-file-name "/ssh:user@gateway|sshx:user@host#42:/etc/hosts")
               (opened (cl-letf (((symbol-function 'find-file) #'identity))
                         (sudo-edit)))
               (hops (tramp-compute-multi-hops (tramp-dissect-file-name opened))))
          (unless (and (equal opened "/ssh:user@gateway|sshx:user@host#42|sudo:root@host:/etc/hosts")
                       (equal (mapcar #'tramp-file-name-method hops) '("ssh" "sshx" "sudo")))
            (check-config--fail "sudo-edit produced %S with hops %S" opened hops))))
    (error
     (check-config--fail "sudo-edit regression failed: %S" err))))

;; Boot this config cleanly in batch mode.
(setq user-emacs-directory check-config-root)
(load (expand-file-name "early-init.el" check-config-root) nil t)
(load (expand-file-name "init.el" check-config-root) nil t)

;; Run cold-start mode smoke BEFORE scanning files (which requires deferred packages).
(check-config--smoke-modes)
(check-config--regressions)
(check-config--scan-files)

(if check-config-errors
    (progn
      (princ (format "\n%d check(s) failed.\n" (length check-config-errors)))
      (kill-emacs 1))
  (princ "All config checks passed.\n"))

;;; check-config.el ends here
