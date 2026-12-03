;;; dired-posframe-tests.el --- Test definitions for dired-posframe  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; URL: https://github.com/conao3/dired-posframe.el

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Test definitions for `dired-posframe'.


;;; Code:

(require 'cl-lib)
(require 'cort)
(require 'wid-edit)
(require 'dired-posframe)


(cort-deftest dired-posframe-test-display
  '((:equal
     (let ((dired-posframe-style 'window-top-right)
           (dired-posframe-parameters '((left-fringe . 8) (right-fringe . 8))))
       (cl-letf (((symbol-function 'posframe-show)
                  (lambda (_buffer &rest args)
                    (list (plist-get args :poshandler)
                          (plist-get args :override-parameters)))))
         (dired-posframe--display "preview")))
     '(posframe-poshandler-window-top-right-corner
       ((left-fringe . 8) (right-fringe . 8))))
    (:equal
     (let ((dired-posframe-style (lambda (_info) '(42 . 10))))
       (cl-letf (((symbol-function 'posframe-show)
                  (lambda (_buffer &rest args)
                    (funcall (plist-get args :poshandler) nil))))
         (dired-posframe--display "preview")))
     '(42 . 10))
    (:equal
     (let ((widget (widget-convert (get 'dired-posframe-parameters 'custom-type))))
       (mapcar (lambda (value) (widget-apply widget :match value))
               '(nil ((left . 0.75) (left-fringe . 8)) 8)))
     '(t t nil))
    (:equal
     (cl-letf (((symbol-function 'frame-parameter)
                (lambda (_frame key)
                  (alist-get key '((internal-border-width . 4)
                                   (left-fringe . 8) (right-fringe . 8))))))
       (dired-posframe--inside-frame
        (lambda (_info) '(-1 . -30))
        '(:parent-frame-width 1276 :parent-frame-height 694
          :posframe-width 266 :posframe-height 120)))
     '(985 . 536))
    (:equal
     (cl-letf (((symbol-function 'face-attribute)
                (lambda (_face attribute &rest _args)
                  (if (eq attribute :background) "unspecified-bg" "black")))
               ((symbol-function 'posframe-show)
                (lambda (_buffer &rest args)
                  (mapcar (lambda (key) (plist-get args key))
                          '(:background-color :foreground-color :internal-border-color)))))
       (dired-posframe--display "preview"))
     '(nil "black" nil))))

(cort-deftest dired-posframe-test-preview-contents
  '((:equal
     (let* ((directory (make-temp-file "dired-posframe-" t))
            (file (expand-file-name "large.png" directory))
            (dired-posframe-file-size-limit 1))
       (unwind-protect
           (progn
             (write-region "too large" nil file)
             (with-temp-buffer
               (list (dired-posframe--insert-preview directory "-al")
                     (and (search-forward "large.png" nil t) t)
                     (dired-buffers-for-dir directory)
                     (dired-posframe--insert-preview file "-al")
                     major-mode
                     (and (looking-at "Exceeds limit") t))))
         (delete-directory directory t)))
     '(t t nil t fundamental-mode t))))

(cort-deftest dired-posframe-test-manual-dismiss
  '((:equal
     (let ((dired-posframe--recent-context nil)
           (dired-posframe-mode nil)
           (hides 0))
       (cl-letf (((symbol-function 'dired-posframe--show)
                  (lambda ()
                    (setq dired-posframe--recent-context (dired-posframe--context))))
                 ((symbol-function 'posframe-hide) (lambda (_buffer) (cl-incf hides))))
         (unwind-protect
             (progn
               (dired-posframe-show)
               (dired-posframe--post-command)
               (let ((visible (= hides 0)))
                 (condition-case nil (keyboard-quit) (quit nil))
                 (list visible hides
                       (advice-member-p #'dired-posframe--advice-hide-force 'keyboard-quit))))
           (advice-remove 'keyboard-quit #'dired-posframe--advice-hide-force))))
     '(t 1 nil))))

(cort-deftest dired-posframe-test-buffer-switch
  '((:equal
     (let ((dired-posframe--recent-context nil)
           (dired-buffer (generate-new-buffer " *preview source*"))
           (events nil))
       (unwind-protect
           (cl-letf (((symbol-function 'dired-posframe--show)
                      (lambda ()
                        (push 'show events)
                        (setq dired-posframe--recent-context (dired-posframe--context))))
                     ((symbol-function 'posframe-hide) (lambda (_buffer) (push 'hide events))))
             (save-window-excursion
               (switch-to-buffer dired-buffer)
               (dired-posframe-mode 1)
               (dired-posframe--post-command)
               (switch-to-buffer (get-buffer-create "*scratch*"))
               (dired-posframe--post-command)
               (switch-to-buffer dired-buffer)
               (dired-posframe--post-command)
               (dired-posframe-mode -1)
               (reverse events)))
         (kill-buffer dired-buffer)))
     '(show hide show hide))))

(cort-deftest dired-posframe-test-multiple-buffers
  '((:equal
     (let ((first (generate-new-buffer " *first preview source*"))
           (second (generate-new-buffer " *second preview source*")))
       (unwind-protect
           (cl-letf (((symbol-function 'dired-posframe--show) #'ignore))
             (with-current-buffer first (dired-posframe-mode 1))
             (with-current-buffer second (dired-posframe-mode 1))
             (kill-buffer first)
             (let ((installed (advice-member-p #'dired-posframe--advice-show 'forward-char)))
               (with-current-buffer second (dired-posframe-mode -1))
               (list (and installed t)
                     (advice-member-p #'dired-posframe--advice-show 'forward-char))))
         (when (buffer-live-p first) (kill-buffer first))
         (kill-buffer second)))
     '(t nil))))

;;; dired-posframe-tests.el ends here
