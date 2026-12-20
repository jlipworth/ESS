;;; ess-test.el --- ESS tests  -*- lexical-binding: t; -*-
;;
;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 2, or (at your option)
;; any later version.
;;
;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.
;;
;; A copy of the GNU General Public License is available at
;; https://www.r-project.org/Licenses/
;;
;;; Commentary:
;; ESS tests

(require 'ert)
(require 'ess-site)

;;; Code:

(unless (fboundp 'provided-mode-derived-p)
  ;; From dev Emacs
  (defun provided-mode-derived-p (mode &rest modes)
    (while (and (not (memq mode modes))
                (setq mode (get mode 'derived-mode-parent))))
    mode))

(ert-deftest ess-mode-inherits-prog-mode ()
  (should (unless nil (provided-mode-derived-p 'ess-mode 'prog-mode))))

;; Ensure that major modes can be invoked without errors:

(ert-deftest R-mode ()
  (should (string= 'ess-r-mode (with-temp-buffer (R-mode) major-mode))))

(ert-deftest ess-jags-mode ()
  (should (string= 'ess-jags-mode (with-temp-buffer (ess-jags-mode) major-mode))))

(ert-deftest ess-bugs-mode ()
  (should (string= 'ess-bugs-mode (with-temp-buffer (ess-bugs-mode) major-mode))))

(ert-deftest ess-julia-mode ()
  (skip-unless (and (require 'julia-mode nil t) (require 'ess-julia)))
  (should (string= 'ess-julia-mode (with-temp-buffer (ess-julia-mode) major-mode))))

(ert-deftest sas-mode ()
  (should (string= 'SAS-mode (with-temp-buffer (SAS-mode) major-mode))))

;; Various tests from e.g. ess-utils.el

(ert-deftest ess-flatten-list ()
  (should (equal (list 'a 'b 'c 'd 'e 'f 'g 'h 'i 'j)
                 (ess-flatten-list '((a . b) c (d . e) (f g h) i . j)))))

(ert-deftest ess-r-flymake-hook-appended ()
  (skip-unless (<= 26 emacs-major-version))
  (require 'ess-r-flymake)
  (should (eq (car (last ess-r-mode-hook)) #'ess-r-setup-flymake)))

(ert-deftest ess-find-exec-completions-test ()
  (let* ((tmp (make-temp-file "ess-exec-" t))
         (good-dir (expand-file-name "good" tmp))
         (unreadable-dir (expand-file-name "no-read" tmp))
         (exec-a (expand-file-name "R-4.3" good-dir))
         (exec-b (expand-file-name "R-devel" good-dir))
         (exec-lower (expand-file-name "r-4.3" good-dir))
         (non-exec (expand-file-name "R-4.4" good-dir))
         (backup (expand-file-name "R-4.3~" good-dir))
         (subdir (expand-file-name "R-4.5" good-dir)))
    (unwind-protect
        (progn
          (make-directory good-dir)
          (make-directory unreadable-dir)
          (make-directory subdir)
          (dolist (f (list exec-a exec-b exec-lower backup))
            (write-region "" nil f)
            (set-file-modes f #o755))
          (write-region "" nil non-exec)
          (set-file-modes non-exec #o644)
          ;; Execute-only directory passes `file-accessible-directory-p'
          ;; but signals `file-error' when listed.
          (set-file-modes unreadable-dir #o111)
          (let ((exec-path (list "" unreadable-dir good-dir))
                (completion-ignore-case nil))
            (should (equal (ess-find-exec-completions "R-4")
                           (list exec-a)))
            (should (equal (sort (ess-find-exec-completions '("R-4" "R-devel"))
                                 #'string<)
                           (list exec-a exec-b)))
            (should (null (ess-find-exec-completions nil)))))
      (ignore-errors (set-file-modes unreadable-dir #o755))
      (delete-directory tmp t))))

(provide 'ess-test)

;;; ess-test.el ends here
