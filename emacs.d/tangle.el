;; This file is used as the entry point for main installation  -*- lexical-binding: t; -*-

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" user-emacs-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load (format "%selpaca-autoloads" repo)))
    ))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Some additional configuration to ensure an optimal run (note: saved for remembering
;; (require 'elpaca-menu-elpa)
;; (setf (alist-get 'packages-url (alist-get 'gnu elpaca-menu-elpas))
;;       "https://git.savannah.gnu.org/gitweb/?p=emacs/elpa.git;a=blob_plain;f=elpa-packages;hb=HEAD"
;;       (alist-get 'packages-url (alist-get 'nongnu elpaca-menu-elpas))
;;       "https://git.savannah.gnu.org/gitweb/?p=emacs/nongnu.git;a=blob_plain;f=elpa-packages;hb=HEAD")
(setq elpaca-queue-limit 5)


;; Install use-package support
(elpaca elpaca-use-package
  (elpaca-use-package-mode)
  (setq use-package-always-ensure t
        use-package-always-defer t))

;; Ensure that the proper compat is used to get compat-macs
(use-package compat :ensure (:wait t))
(use-package org-contrib :ensure (:wait t))

(when (featurep 'eldoc) (unload-feature 'eldoc t))
(setq custom-delayed-init-variables '())
(defvar global-eldoc-mode nil)

(elpaca eldoc
  (require 'eldoc)
  (global-eldoc-mode)) ;; This is usually enabled by default by Emacs

;; Transclusion is needed, so install it :)
(use-package org-transclusion :ensure (:wait t))

;; Define helper function
(defun tangle-current-file (file)
  "Helpers which is designed to 1. transclude, 2. tangle, 3. clean the transclude a given FILE."
  (message "##### %s"file)
  (with-current-buffer (find-file-noselect file)
    (org-transclusion-add-all)
    (org-babel-tangle)
    (org-transclusion-remove-all)))

;; And now tangle everything
(setq org-confirm-babel-evaluate nil)
(dolist (file command-line-args-left)
  (tangle-current-file file))
