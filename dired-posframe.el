;;; dired-posframe.el --- Peep Dired items using posframe  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 1.0.0
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1") (posframe "0.7"))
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

;; Peep Dired items using posframe.

;; To use this package, simply add this to your init.el:
;;   (add-hook 'dired-mode-hook 'dired-posframe-mode)

;; Or, you can use manual dired-posframe.  Hide posframe to type C-g.
;;   (define-key global-map (kbd "C-*") 'dired-posframe-show)


;;; Code:

(require 'posframe)
(require 'dired)
(require 'seq)

(defgroup dired-posframe nil
  "Peep Dired items using posframe."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/dired-posframe.el"))

(defcustom dired-posframe-file-size-limit (* 1 1024 1024)
  "File size limit in Bytes.
Large files are often binary files, resulting in slow performance.
The default value is 1MB."
  :group 'dired-posframe
  :type 'integer)

(defcustom dired-posframe-enable-modes '(image-mode)
  "Major mode automatically enabled.

The dired-posframe can enable major mode to displays the file with
the appropriate font lock and to display images as images rather
than characters.

You can enable it by listing `major-mode' in this variable."
  :group 'dired-posframe
  :type 'sexp)

(defconst dired-posframe--styles
  '((frame-bottom-center      . posframe-poshandler-frame-bottom-center)
    (frame-bottom-left        . posframe-poshandler-frame-bottom-left-corner)
    (frame-bottom-right       . posframe-poshandler-frame-bottom-right-corner)
    (frame-center             . posframe-poshandler-frame-center)
    (frame-top-center         . posframe-poshandler-frame-top-center)
    (frame-top-left           . posframe-poshandler-frame-top-left-corner)
    (frame-top-right          . posframe-poshandler-frame-top-right-corner)
    (point-bottom-left        . posframe-poshandler-point-bottom-left-corner)
    (point-bottom-left-upward . posframe-poshandler-point-bottom-left-corner-upward)
    (point-top-left           . posframe-poshandler-point-top-left-corner)
    (point                    . posframe-poshandler-point-bottom-left-corner)
    (window-bottom-center     . posframe-poshandler-window-bottom-center)
    (window-bottom-left       . posframe-poshandler-window-bottom-left-corner)
    (window-bottom-right      . posframe-poshandler-window-bottom-right-corner)
    (window-center            . posframe-poshandler-window-center)
    (window-top-center        . posframe-poshandler-window-top-center)
    (window-top-left          . posframe-poshandler-window-top-left-corner)
    (window-top-right         . posframe-poshandler-window-top-right-corner))
  "Built-in styles and their posframe position handlers.")

(defcustom dired-posframe-style 'point
  "Built-in preview position or a posframe position handler.
A handler is a function that accepts the INFO plist described in
`posframe-show' and returns a cons of pixel coordinates (X . Y)."
  :group 'dired-posframe
  :type `(choice
          ,@(mapcar (lambda (style) (list 'const (car style)))
                    dired-posframe--styles)
          function))

(defcustom dired-posframe-font nil
  "The font used by dired-posframe.
When nil, Using current frame's font as fallback."
  :group 'dired-posframe
  :type '(choice (const :tag "inherit" nil)
                 string))

(defcustom dired-posframe-width 80
  "The width of dired-posframe."
  :group 'dired-posframe
  :type '(choice (const :tag "default" nil)
                 number))

(defcustom dired-posframe-height 40
  "The height of dired-posframe."
  :group 'dired-posframe
  :type '(choice (const :tag "default" nil)
                 number))

(defcustom dired-posframe-min-width 80
  "The width of dired-min-posframe."
  :group 'dired-posframe
  :type '(choice (const :tag "non-width" nil)
                 number))

(defcustom dired-posframe-min-height nil
  "The height of dired-min-posframe."
  :group 'dired-posframe
  :type '(choice (const :tag "non-width" nil)
                 number))

(defcustom dired-posframe-border-width 1
  "The border width used by dired-posframe.
When 0, no border is showed."
  :group 'dired-posframe
  :type '(choice (const :tag "non-width" nil)
                 number))

(defcustom dired-posframe-parameters nil
  "Alist of frame parameters passed to `posframe-show'.
Preview placement is controlled by `dired-posframe-style'."
  :group 'dired-posframe
  :type '(alist :key-type symbol :value-type sexp))

(defface dired-posframe
  '((t (:inherit default)))
  "Face used by the dired-posframe."
  :group 'dired-posframe)

(defface dired-posframe-border
  '((t (:background "gray50")))
  "Face used by the dired-posframe's border."
  :group 'dired-posframe)

(defvar dired-posframe-mode)
(defvar dired-posframe-use-post-command-hook)
(defvar dired-posframe--recent-context nil
  "Point, buffer and window for the last preview attempt.")

(defun dired-posframe--context ()
  "Return the current point, buffer and selected window."
  (list (point) (current-buffer) (selected-window)))

(defun dired-posframe--post-command ()
  "Hide or update the preview after the current command."
  (when (and dired-posframe-use-post-command-hook
             (or dired-posframe-mode dired-posframe--recent-context))
    (let ((context (dired-posframe--context)))
      (when (and dired-posframe--recent-context
                 (not (equal (cdr context) (cdr dired-posframe--recent-context))))
        (dired-posframe--hide)
        (setq dired-posframe--recent-context nil))
      (when (and dired-posframe-mode
                 (not (equal context dired-posframe--recent-context)))
        (dired-posframe--show)))))

(defcustom dired-posframe-use-post-command-hook t
  "If non-nil, enable additional useful features using `post-command-hook'.
Those features are useful but it makes your Emacs slightly slow
because it uses `post-command-hook'.

Features:
  - Hide dired-posframe when lost window focus.
  - Show dired-posframe when get window focus."
  :group 'dired-posframe
  :type 'boolean
  :set (lambda (sym val)
         (set-default sym val)
         (if val
             (add-hook 'post-command-hook #'dired-posframe--post-command)
           (remove-hook 'post-command-hook #'dired-posframe--post-command))))


;;; Functions

(defvar dired-posframe-buffer " *dired-posframe-buffer*"
  "The posframe-buffer used by dired-posframe.")

(defun dired-posframe--face-color (face attribute)
  "Return FACE's resolved color for ATTRIBUTE, or nil."
  (let ((color (face-attribute face attribute nil t)))
    (unless (member color '(unspecified "unspecified-fg" "unspecified-bg"))
      color)))

(defun dired-posframe--inside-frame (handler info)
  "Call HANDLER with INFO and resolve offsets from the right and bottom."
  (pcase-let* ((`(,x . ,y) (funcall handler info))
               (frame (plist-get info :posframe))
               (border (* 2 (or (frame-parameter frame 'internal-border-width) 0))))
    ;; The combined resize/move API treats negative coordinates literally.
    (cons (if (< x 0)
              (+ x (- (plist-get info :parent-frame-width)
                      (plist-get info :posframe-width)
                      border
                      (or (frame-parameter frame 'left-fringe) 0)
                      (or (frame-parameter frame 'right-fringe) 0)))
            x)
          (if (< y 0)
              (+ y (- (plist-get info :parent-frame-height)
                      (plist-get info :posframe-height)
                      border))
            y))))

(defun dired-posframe--display (buf)
  "Display BUF via `posframe' by `dired-posframe-style'."
  (let* ((style dired-posframe-style)
         (handler (or (cdr (assq style dired-posframe--styles)) style))
         (handler (if (functionp handler)
                      handler
                    #'posframe-poshandler-point-bottom-left-corner))
         (poshandler
          ;; Older posframe releases use set-frame-position directly.
          (if (and (fboundp 'set-frame-size-and-position-pixelwise)
                   (fboundp 'posframe--set-frame-size-and-position)
                   dired-posframe-width dired-posframe-height
                   (memq style '(frame-top-right frame-bottom-left frame-bottom-right)))
              (apply-partially #'dired-posframe--inside-frame handler)
            handler)))
    (posframe-show
     buf
     :font dired-posframe-font
     :position (point)
     :poshandler poshandler
     :background-color (dired-posframe--face-color 'dired-posframe :background)
     :foreground-color (dired-posframe--face-color 'dired-posframe :foreground)
     :internal-border-width dired-posframe-border-width
     :internal-border-color (dired-posframe--face-color 'dired-posframe-border :background)
     :override-parameters dired-posframe-parameters
     :height dired-posframe-height
     :width dired-posframe-width
     :min-height dired-posframe-min-height
     :min-width dired-posframe-min-width)))

(defun dired-posframe--hide ()
  "Hide dired-posframe and remove any manual dismissal advice."
  (advice-remove 'keyboard-quit #'dired-posframe--advice-hide-force)
  (posframe-hide dired-posframe-buffer))

(defun dired-posframe--insert-preview (path switches)
  "Insert a preview of PATH, using SWITCHES for directory listings.
Return non-nil when a preview is available."
  (let ((inhibit-read-only t)
        (mode 'fundamental-mode))
    (erase-buffer)
    (prog1
        (condition-case nil
            (cond
             ((file-directory-p path)
              (when (file-accessible-directory-p path)
                (insert-directory (file-name-as-directory path) switches nil t)
                t))
             ((and (file-regular-p path) (file-readable-p path))
              (let ((size (file-attribute-size (file-attributes path))))
                (if (< dired-posframe-file-size-limit size)
                    (insert (format "Exceeds limit; %dMB < %dMB"
                                    (/ dired-posframe-file-size-limit (* 1024 1024))
                                    (/ size (* 1024 1024))))
                  (insert-file-contents path)
                  (let ((candidate (assoc-default path auto-mode-alist #'string-match)))
                    (when (memq candidate dired-posframe-enable-modes)
                      (setq mode candidate))))
                t)))
          (file-error nil))
      (set-auto-mode-0 mode (eq mode 'fundamental-mode))
      (goto-char (point-min)))))

(defun dired-posframe--show ()
  "Show dired-posframe for current Dired item."
  (setq dired-posframe--recent-context (dired-posframe--context))
  (let ((path (and (derived-mode-p 'dired-mode) (dired-get-filename nil t)))
        (switches (or (and (boundp 'dired-actual-switches) dired-actual-switches)
                      dired-listing-switches)))
    (if (and path
             (posframe-workable-p)
             (with-current-buffer (get-buffer-create dired-posframe-buffer)
               (let ((default-directory (file-name-directory path)))
                 (dired-posframe--insert-preview path switches))))
        (dired-posframe--display dired-posframe-buffer)
      (dired-posframe--hide)
      nil)))

;;;###autoload
(defun dired-posframe-show ()
  "Show dired-posframe manually without enabling `dired-posframe-mode'.
To hide, invoke `keyboard-quit'."
  (interactive)
  (when (dired-posframe--show)
    (advice-add 'keyboard-quit :before #'dired-posframe--advice-hide-force)))


;;; Advices

(defun dired-posframe--advice-show (fn &rest args)
  "Call FN with ARGS and update the preview."
  (prog1 (apply fn args)
    (when (and dired-posframe-mode
               (not (equal (dired-posframe--context) dired-posframe--recent-context)))
      (dired-posframe--show))))

(defun dired-posframe--advice-hide (&rest _args)
  "Hide the preview before a Dired command or quit."
  (when dired-posframe-mode
    (setq dired-posframe--recent-context (dired-posframe--context))
    (dired-posframe--hide)))

(defun dired-posframe--advice-hide-force (&rest _args)
  "Dismiss a manually opened preview before quitting."
  (dired-posframe--hide))


;;; Main

(defvar dired-posframe-advice-alist
  '((forward-char        . dired-posframe--advice-show)
    (backward-char       . dired-posframe--advice-show)
    (dired-next-line     . dired-posframe--advice-show)
    (dired-previous-line . dired-posframe--advice-show)
    (dired-next-dirline  . dired-posframe--advice-show)
    (dired-prev-dirline  . dired-posframe--advice-show)
    (mouse-set-point     . dired-posframe--advice-show)
    (dired-find-file     . dired-posframe--advice-hide)
    (keyboard-quit       . dired-posframe--advice-hide))
  "Alist for dired-posframe advice.
See `dired-posframe-setup' and `dired-posframe-teardown'.")

(defun dired-posframe-setup ()
  "Set up dired-posframe in the current buffer."
  (add-hook 'kill-buffer-hook #'dired-posframe-teardown nil t)
  (add-hook 'change-major-mode-hook #'dired-posframe-teardown nil t)
  (pcase-dolist (`(,sym . ,fn) dired-posframe-advice-alist)
    (advice-add sym (if (eq fn #'dired-posframe--advice-hide) :before :around) fn))
  (dired-posframe--show))

(defun dired-posframe-teardown ()
  "Tear down dired-posframe in the current buffer."
  (remove-hook 'kill-buffer-hook #'dired-posframe-teardown t)
  (remove-hook 'change-major-mode-hook #'dired-posframe-teardown t)
  (when (eq (current-buffer) (nth 1 dired-posframe--recent-context))
    (dired-posframe--hide)
    (setq dired-posframe--recent-context nil))
  (unless (seq-some (lambda (buffer)
                     (and (not (eq buffer (current-buffer)))
                          (buffer-local-value 'dired-posframe-mode buffer)))
                   (buffer-list))
    (pcase-dolist (`(,sym . ,fn) dired-posframe-advice-alist)
      (advice-remove sym fn))))

;;;###autoload
(define-minor-mode dired-posframe-mode
  "Automatically preview the selected Dired item in a child frame."
  :lighter " dired-pf"
  :group 'dired-posframe
  (if dired-posframe-mode
      (dired-posframe-setup)
    (dired-posframe-teardown)))

(provide 'dired-posframe)

;;; dired-posframe.el ends here
