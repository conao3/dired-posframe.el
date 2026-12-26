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
(require 'ert)
(require 'warnings)
(require 'wid-edit)
(require 'dired-posframe)

(defmacro dired-posframe-test--with-directory (directory &rest body)
  "Run BODY with DIRECTORY bound to an isolated temporary directory."
  (declare (indent 1))
  `(let* ((temporary-file-directory default-directory)
          (,directory (make-temp-file ".dired-posframe-test-" t)))
     (unwind-protect (progn ,@body)
       (delete-directory ,directory t))))

(defun dired-posframe-test--write (directory name data)
  "Write DATA literally to NAME under DIRECTORY and return its path."
  (let ((path (expand-file-name name directory))
        (coding-system-for-write 'no-conversion))
    (write-region data nil path nil 'silent)
    path))

(defmacro dired-posframe-test--with-dired (directory &rest body)
  "Display a Dired buffer for DIRECTORY and run BODY with stubbed display."
  (declare (indent 1))
  `(let* ((source (dired-noselect ,directory "-al"))
          (dired-posframe-buffer " *dired-posframe-test-preview*")
          (dired-posframe--recent-context nil)
          (dired-posframe--manual-source nil)
          (dired-posframe-use-post-command-hook t)
          (events nil))
     (unwind-protect
         (cl-letf (((symbol-function 'posframe-workable-p) (lambda () t))
                   ((symbol-function 'posframe-show)
                    (lambda (buffer &rest _args)
                      (push (with-current-buffer buffer (buffer-string)) events)
                      'displayed))
                   ((symbol-function 'posframe-hide)
                    (lambda (_buffer) (push 'hide events))))
           (unwind-protect
               (save-window-excursion
                 (switch-to-buffer source)
                 ,@body)
             (when (buffer-live-p source)
               (kill-buffer source))))
       (let ((preview-buffer (get-buffer dired-posframe-buffer)))
         (when preview-buffer (kill-buffer preview-buffer))))))

(ert-deftest dired-posframe-test-position-dispatch ()
  (let ((dired-posframe-width nil)
        (dired-posframe-parameters '((left-fringe . 8) (right-fringe . 8))))
    (cl-letf (((symbol-function 'posframe-show)
               (lambda (_buffer &rest args)
                 (should (equal (plist-get args :override-parameters)
                                dired-posframe-parameters))
                 (plist-get args :poshandler))))
      (dolist (entry dired-posframe--styles)
        (let ((dired-posframe-style (car entry)))
          ;; Posframe 0.7 lacks some handlers; those styles use the default.
          (should (eq (dired-posframe--display "preview")
                      (if (fboundp (cdr entry))
                          (cdr entry)
                        'posframe-poshandler-point-bottom-left-corner)))))
      (let ((dired-posframe-style 'window-top-right))
        (should (eq (dired-posframe--display "preview")
                    'posframe-poshandler-window-top-right-corner)))
      (let ((dired-posframe-style 'not-a-style))
        (should (eq (dired-posframe--display "preview")
                    'posframe-poshandler-point-bottom-left-corner)))
      (let ((dired-posframe-style (lambda (_info) '(42 . 10))))
        (should (equal (funcall (dired-posframe--display "preview") nil)
                       '(42 . 10)))))))

(ert-deftest dired-posframe-test-frame-offsets ()
  (cl-letf (((symbol-function 'frame-parameter)
             (lambda (_frame key)
               (alist-get key '((internal-border-width . 4)
                                (left-fringe . 8) (right-fringe . 8))))))
    (should (equal (dired-posframe--inside-frame
                    (lambda (_info) '(-1 . -30))
                    '(:parent-frame-width 1276 :parent-frame-height 694
                      :posframe-width 266 :posframe-height 120))
                   '(985 . 536)))))

(ert-deftest dired-posframe-test-colors-and-parameters ()
  (let ((widget (widget-convert (get 'dired-posframe-parameters 'custom-type))))
    (should (widget-apply widget :match nil))
    (should (widget-apply widget :match '((left . 0.75) (left-fringe . 8))))
    (should-not (widget-apply widget :match 8)))
  (cl-letf (((symbol-function 'face-attribute)
             (lambda (_face attribute &rest _args)
               (if (eq attribute :background) "unspecified-bg" "black")))
            ((symbol-function 'posframe-show)
             (lambda (_buffer &rest args)
               (mapcar (lambda (key) (plist-get args key))
                       '(:background-color :foreground-color :internal-border-color)))))
    (should (equal (dired-posframe--display "preview") '(nil "black" nil)))))

(ert-deftest dired-posframe-test-directory-preview ()
  (dired-posframe-test--with-directory directory
    (dired-posframe-test--write directory "greeting.txt" "hello")
    (let ((preview (dired-posframe--prepare-preview directory "-al")))
      (should (string-match-p "greeting\\.txt" (car preview)))
      (should-not (cdr preview))
      (should-not (dired-buffers-for-dir directory)))))

(ert-deftest dired-posframe-test-decodes-text-without-visiting ()
  (dired-posframe-test--with-directory directory
    (let* ((text "café 日本語\n")
           (path (dired-posframe-test--write
                  directory "greeting.el" (encode-coding-string text 'utf-8-dos)))
           (dired-posframe-enable-modes '(emacs-lisp-mode)))
      (should (equal (dired-posframe--prepare-preview path "-al")
                     (cons text 'emacs-lisp-mode)))
      (should-not (get-file-buffer path)))))

(ert-deftest dired-posframe-test-size-limit-and-growing-file ()
  (dired-posframe-test--with-directory directory
    (let ((exact (dired-posframe-test--write directory "exact.txt" "abc"))
          (large (dired-posframe-test--write directory "large.png" "12345"))
          (dired-posframe-file-size-limit 3))
      (should (equal (dired-posframe--prepare-preview exact "-al") '("abc")))
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (lambda (&rest _args) (ert-fail "Oversized file was read"))))
        (should (equal (car (dired-posframe--prepare-preview large "-al"))
                       "Exceeds limit: 5 bytes (limit: 3 bytes)\n")))
      (with-temp-buffer
        (should (equal (car (dired-posframe--prepare-file large large 3))
                       "Exceeds limit: more than 3 bytes\n"))
        (should (= (buffer-size) 4))))))

(ert-deftest dired-posframe-test-line-limit ()
  (dired-posframe-test--with-directory directory
    (let ((path (dired-posframe-test--write directory "lines.txt" "one\ntwo\nthree"))
          (empty (dired-posframe-test--write directory "empty.txt" ""))
          (dired-posframe-preview-line-limit 2))
      (should (equal (car (dired-posframe--prepare-preview path "-al"))
                     "one\ntwo\n[Preview truncated]\n"))
      (should (equal (car (dired-posframe--prepare-preview empty "-al")) ""))
      (should (string-suffix-p "\n[Preview truncated]\n"
                               (car (dired-posframe--prepare-preview directory "-al"))))
      (let ((dired-posframe-preview-line-limit 3))
        (should (equal (car (dired-posframe--prepare-preview path "-al"))
                       "one\ntwo\nthree")))
      (let ((dired-posframe-preview-line-limit nil))
        (should (equal (car (dired-posframe--prepare-preview path "-al"))
                       "one\ntwo\nthree"))))))

(defconst dired-posframe-test--png
  (base64-decode-string
   "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR4nGP4z8DwHwAFAAH/iZk9HQAAAABJRU5ErkJggg==")
  "Small PNG image fixture.")

(ert-deftest dired-posframe-test-binary-and-image-data ()
  (dired-posframe-test--with-directory directory
    (let* ((binary (dired-posframe-test--write directory "opaque.bin" "hi\0bye"))
           (misnamed (dired-posframe-test--write directory "plain.png" "Not an image"))
           (image (dired-posframe-test--write directory "image" dired-posframe-test--png))
           (dired-posframe-preview-line-limit 1))
      (should (equal (dired-posframe--prepare-preview binary "-al")
                     '("Binary file: preview unavailable.\n")))
      (should (equal (dired-posframe--prepare-preview misnamed "-al")
                     '("Not an image")))
      (cl-letf (((symbol-function 'image-type-from-buffer)
                 (lambda ()
                   (when (string-prefix-p "\211PNG" (buffer-string)) 'png))))
        (should (equal (dired-posframe--prepare-preview image "-al")
                       (cons dired-posframe-test--png 'image-mode))))
      (let ((dired-posframe-enable-modes nil))
        (should (equal (dired-posframe--prepare-preview image "-al")
                       '("Binary file: preview unavailable.\n")))))))

(ert-deftest dired-posframe-test-symlink-target-metadata ()
  (dired-posframe-test--with-directory directory
    (let* ((target (dired-posframe-test--write directory "target.txt" "12345"))
           (link (expand-file-name "link" directory))
           (broken (expand-file-name "broken" directory))
           (cycle (expand-file-name "cycle" directory))
           (dired-posframe-file-size-limit 4))
      (condition-case nil
          (progn
            (make-symbolic-link target link)
            (make-symbolic-link (expand-file-name "missing" directory) broken)
            (make-symbolic-link cycle cycle))
        (file-error (ert-skip "Symbolic links are unavailable")))
      (should (equal (car (dired-posframe--prepare-preview link "-al"))
                     "Exceeds limit: 5 bytes (limit: 4 bytes)\n"))
      (let ((dired-posframe-file-size-limit 5))
        (should (equal (dired-posframe--prepare-preview link "-al") '("12345"))))
      (should-not (dired-posframe--prepare-preview broken "-al"))
      (should-not (dired-posframe--prepare-preview cycle "-al")))))

(ert-deftest dired-posframe-test-unreadable-file-and-file-errors ()
  (dired-posframe-test--with-directory directory
    (let ((path (dired-posframe-test--write directory "sample.txt" "data")))
      (cl-letf (((symbol-function 'file-readable-p) (lambda (_path) nil))
                ((symbol-function 'insert-file-contents-literally)
                 (lambda (&rest _args) (ert-fail "Unreadable file was read"))))
        (should-not (dired-posframe--prepare-preview path "-al")))
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (lambda (&rest _args) (signal 'file-error '("Read failed")))))
        (should-not (dired-posframe--prepare-preview path "-al"))))))

(ert-deftest dired-posframe-test-skips-fifo ()
  (skip-unless (executable-find "mkfifo"))
  (dired-posframe-test--with-directory directory
    (let ((path (expand-file-name "pipe" directory)))
      (should (= 0 (call-process "mkfifo" nil nil nil path)))
      (cl-letf (((symbol-function 'insert-file-contents-literally)
                 (lambda (&rest _args) (ert-fail "FIFO opened for reading"))))
        (should-not (dired-posframe--prepare-preview path "-al"))))))

(ert-deftest dired-posframe-test-remote-preview-is-opt-in ()
  (let ((dired-posframe-preview-remote-files nil)
        (remote "/ssh:example.invalid:/test"))
    (let ((orig-truename (symbol-function 'file-truename))
          resolved)
      (cl-letf (((symbol-function 'file-truename)
                 (lambda (path &rest args)
                   (if (equal path remote)
                       (progn (setq resolved t) nil)
                     (apply orig-truename path args)))))
        (should-not (dired-posframe--prepare-preview remote "-al")))
      (should-not resolved))
    (let ((orig-directory-p (symbol-function 'file-directory-p)))
      (cl-letf (((symbol-function 'file-truename) (lambda (_path) remote))
                ((symbol-function 'file-directory-p)
                 (lambda (path)
                   (if (equal path remote)
                       (ert-fail "Remote link target was accessed")
                     (funcall orig-directory-p path)))))
        (should-not (dired-posframe--prepare-preview "/local/link" "-al"))))
    (let ((dired-posframe-preview-remote-files t))
      (cl-letf (((symbol-function 'file-truename) #'identity)
                ((symbol-function 'file-directory-p) (lambda (_path) 'directory))
                ((symbol-function 'file-accessible-directory-p) (lambda (_path) t))
                ((symbol-function 'insert-directory)
                 (lambda (&rest _args) (insert "listing\n"))))
        (should (equal (dired-posframe--prepare-preview remote "-al") '("listing\n")))))))

(ert-deftest dired-posframe-test-render-mode-and-file-local-variables ()
  (let* ((text ";; -*- eval: (error \"unexpected evaluation\"); -*-\n")
         (preview (cons text 'emacs-lisp-mode)))
    (with-temp-buffer
      (dired-posframe--render-preview preview)
      (should (eq major-mode 'emacs-lisp-mode))
      (should (equal (buffer-string) text))
      (should buffer-read-only)
      (should-not (buffer-modified-p))
      (should (= (point) (point-min)))
      (dired-posframe--render-preview '("plain"))
      (should (eq major-mode 'fundamental-mode))
      (should (equal (buffer-string) "plain")))))

(ert-deftest dired-posframe-test-manual-command-and-quit ()
  (dired-posframe-test--with-directory directory
    (let ((file (dired-posframe-test--write directory "file.txt" "preview")))
      (dired-posframe-test--with-dired directory
        (should (dired-goto-file file))
        (call-interactively #'dired-posframe-show)
        (should (equal events '("preview")))
        (dired-posframe--post-command)
        (should (equal events '("preview")))
        (condition-case nil (keyboard-quit) (quit nil))
        (should (equal events '(hide "preview")))
        (should-not (advice-member-p #'dired-posframe--advice-hide-force
                                     'keyboard-quit))))))

(ert-deftest dired-posframe-test-warns-without-posframe-support ()
  (dired-posframe-test--with-directory directory
    (let ((file (dired-posframe-test--write directory "file.txt" "preview"))
          (warnings nil))
      (dired-posframe-test--with-dired directory
        (cl-letf (((symbol-function 'posframe-workable-p) (lambda () nil))
                  ((symbol-function 'display-warning)
                   (lambda (_type message &rest _args) (push message warnings))))
          (should (dired-goto-file file))
          (should-not (call-interactively #'dired-posframe-show))
          (should (= (length warnings) 1))
          (should (string-match-p "posframe" (car warnings)))
          (should-not (member "preview" events))
          (should-not dired-posframe--manual-source)
          (should-not (advice-member-p #'dired-posframe--advice-hide-force
                                       'keyboard-quit))
          (goto-char (point-min))
          (should-not (call-interactively #'dired-posframe-show))
          (should (= (length warnings) 1)))))))

(ert-deftest dired-posframe-test-manual-preview-closes-with-source ()
  (dired-posframe-test--with-directory directory
    (let ((file (dired-posframe-test--write directory "file.txt" "preview")))
      (dired-posframe-test--with-dired directory
        (should (dired-goto-file file))
        (call-interactively #'dired-posframe-show)
        (kill-buffer (current-buffer))
        (should (equal events '(hide "preview")))
        (should-not dired-posframe--manual-source)
        (should-not (advice-member-p #'dired-posframe--advice-hide-force
                                     'keyboard-quit))))))

(ert-deftest dired-posframe-test-auto-navigation-and-focus ()
  (dired-posframe-test--with-directory directory
    (let ((first (dired-posframe-test--write directory "a.txt" "first"))
          (other (generate-new-buffer " *dired-posframe-other*")))
      (dired-posframe-test--write directory "b.txt" "second")
      (unwind-protect
          (dired-posframe-test--with-dired directory
            (should (dired-goto-file first))
            (dired-posframe-mode 1)
            (dired-next-line 1)
            (should (equal events '("second" "first")))
            (switch-to-buffer other)
            (dired-posframe--post-command)
            (switch-to-buffer source)
            (dired-posframe--post-command)
            (dired-posframe-mode -1)
            (should (equal events '(hide "second" hide "second" "first"))))
        (kill-buffer other)))))

(ert-deftest dired-posframe-test-navigation-without-post-command-hook ()
  (dired-posframe-test--with-directory directory
    (let ((first (dired-posframe-test--write directory "a.txt" "first")))
      (dired-posframe-test--write directory "b.txt" "second")
      (dired-posframe-test--with-dired directory
        (let ((dired-posframe-use-post-command-hook nil))
          (should (dired-goto-file first))
          (dired-posframe-mode 1)
          (dired-next-line 1)
          (should (equal events '("second" "first"))))))))

(ert-deftest dired-posframe-test-advice-survives-second-buffer ()
  (let ((first (generate-new-buffer " *dired-posframe-first*"))
        (second (generate-new-buffer " *dired-posframe-second*")))
    (unwind-protect
        (progn
          (with-current-buffer first (dired-posframe-mode 1))
          (with-current-buffer second (dired-posframe-mode 1))
          (kill-buffer first)
          (should (advice-member-p #'dired-posframe--advice-show 'dired-next-line))
          (with-current-buffer second (dired-posframe-mode -1))
          (should-not (advice-member-p #'dired-posframe--advice-show 'dired-next-line)))
      (when (buffer-live-p first) (kill-buffer first))
      (kill-buffer second))))

;;; dired-posframe-tests.el ends here
