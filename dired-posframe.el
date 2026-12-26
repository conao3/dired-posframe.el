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
  "Maximum file size to preview, in bytes.
Larger files get a notice instead of having their contents read."
  :group 'dired-posframe
  :type 'integer)

(defcustom dired-posframe-preview-line-limit nil
  "Maximum number of text or directory lines to keep in a preview.
A positive integer limits the preview to that many lines and adds a
truncation notice when more lines exist.  Nil keeps all lines.
This never truncates images or overrides the file-size limit."
  :group 'dired-posframe
  :type '(choice (const :tag "No line limit" nil) integer))

(defcustom dired-posframe-preview-remote-files nil
  "Whether to preview remote files and directories.
Leave this nil to keep Dired navigation from opening remote connections
or fetching remote file contents for a preview."
  :group 'dired-posframe
  :type 'boolean)

(defcustom dired-posframe-enable-modes '(image-mode)
  "Major modes allowed in the preview buffer.
Text previews use a matching mode from `auto-mode-alist' if listed
here.  Include `image-mode' to display recognized image data as an image."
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
  "The minimum width of dired-posframe in columns."
  :group 'dired-posframe
  :type '(choice (const :tag "Default minimum width" nil)
                 number))

(defcustom dired-posframe-min-height nil
  "The minimum height of dired-posframe in lines."
  :group 'dired-posframe
  :type '(choice (const :tag "Default minimum height" nil)
                 number))

(defcustom dired-posframe-border-width 1
  "The border width of dired-posframe in pixels.
Use 0 for no border."
  :group 'dired-posframe
  :type '(choice (const :tag "Default border width" nil)
                 number))

(defcustom dired-posframe-parameters nil
  "Alist of frame parameters passed to `posframe-show'.
Each element has the form (PARAMETER . VALUE), passed via
`:override-parameters'.  For example, to add 8-pixel fringes and
slight transparency:

  (setq dired-posframe-parameters
        \\='((left-fringe . 8)
          (right-fringe . 8)
          (alpha . 95)))

Placement, size, and font parameters such as `left', `top', `width',
`height', and `font' are overwritten by `posframe-show' after frame
creation.  Use `dired-posframe-style' for placement (a built-in style
symbol or a custom poshandler function), and `dired-posframe-width',
`dired-posframe-height', and `dired-posframe-font' for size and font."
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
(defvar dired-posframe--manual-source nil
  "Source buffer of a manually displayed preview.")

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

(defun dired-posframe--clear-manual-source ()
  "Stop tracking the source buffer of a manual preview."
  (when (buffer-live-p dired-posframe--manual-source)
    (with-current-buffer dired-posframe--manual-source
      (remove-hook 'kill-buffer-hook #'dired-posframe--hide-manual t)
      (remove-hook 'change-major-mode-hook #'dired-posframe--hide-manual t)))
  (setq dired-posframe--manual-source nil))

(defun dired-posframe--hide-manual ()
  "Dismiss the manual preview when its source buffer goes away."
  (when (eq (current-buffer) (nth 1 dired-posframe--recent-context))
    (setq dired-posframe--recent-context nil))
  (dired-posframe--hide))

(defun dired-posframe--hide ()
  "Hide dired-posframe and stop tracking any manual preview."
  (dired-posframe--clear-manual-source)
  (advice-remove 'keyboard-quit #'dired-posframe--advice-hide-force)
  (posframe-hide dired-posframe-buffer))

(defun dired-posframe--text-preview (&optional mode)
  "Return the current text as a preview, optionally with major MODE."
  (goto-char (point-min))
  (let ((limit dired-posframe-preview-line-limit))
    (when (and (integerp limit) (> limit 0))
      (forward-line limit)))
  (cons (if (= (point) (point-min))
            (buffer-string)
          (concat (buffer-substring-no-properties (point-min) (point))
                  (when (< (point) (point-max)) "[Preview truncated]\n")))
        mode))

(defun dired-posframe--size-notice (size)
  "Return a preview notice for an oversized file of SIZE bytes."
  (cons (format "Exceeds limit: %d bytes (limit: %d bytes)\n"
                size dired-posframe-file-size-limit)
        nil))

(defun dired-posframe--file-mode (path target)
  "Return an allowed major mode for PATH, falling back to TARGET."
  (let ((mode (or (assoc-default path auto-mode-alist #'string-match)
                  (assoc-default target auto-mode-alist #'string-match))))
    (and (symbolp mode) (memq mode dired-posframe-enable-modes) mode)))

(defun dired-posframe--prepare-file (path target size)
  "Return a preview for PATH, which resolves to TARGET of SIZE bytes."
  (let ((limit dired-posframe-file-size-limit))
    (if (> size limit)
        (dired-posframe--size-notice size)
      (set-buffer-multibyte nil)
      ;; Read raw bytes once.  In particular, don't expand compressed files,
      ;; run format conversions, or interpret file-local variables.
      (insert-file-contents-literally target nil 0 (1+ limit))
      (cond
       ((> (buffer-size) limit)
        ;; The file grew between the metadata check and the read.
        (cons (format "Exceeds limit: more than %d bytes\n" limit) nil))
       ((and (memq 'image-mode dired-posframe-enable-modes)
             (image-type-from-buffer))
        (cons (buffer-string) 'image-mode))
       (t
        (let ((text (decode-coding-string
                     (buffer-string)
                     (detect-coding-region (point-min) (point-max) t)))
              ;; Image previews have already been handled above.
              (mode (unless (equal dired-posframe-enable-modes '(image-mode))
                      (dired-posframe--file-mode path target))))
          (if (string-match-p "[\0-\10\13\16-\37\177]" text)
              (cons "Binary file: preview unavailable.\n" nil)
            (erase-buffer)
            (set-buffer-multibyte t)
            (insert text)
            (dired-posframe--text-preview
             (unless (eq mode 'image-mode) mode)))))))))

(defun dired-posframe--previewable-path-p (path)
  "Return non-nil if PATH may be accessed for a preview."
  (or dired-posframe-preview-remote-files (not (file-remote-p path))))

(defun dired-posframe--prepare-preview (path switches)
  "Return a (STRING . MODE) preview of PATH, or nil if unavailable.
Use SWITCHES for directory listings.  A nil MODE means plain text.
Do not visit files, activate major modes, or touch any display buffer."
  (when (dired-posframe--previewable-path-p path)
    (condition-case nil
        (let ((target
               ;; Don't let a local link start a remote lookup during
               ;; resolution.  Some Emacs versions signal a plain error
               ;; rather than a file-error for a cyclic link.
               (let ((file-name-handler-alist
                      (and dired-posframe-preview-remote-files
                           file-name-handler-alist)))
                 (ignore-errors (file-truename path)))))
          (when (and target (dired-posframe--previewable-path-p target))
            (with-temp-buffer
              (let ((default-directory (file-name-directory target)))
                (cond
                 ((file-directory-p target)
                  (when (file-accessible-directory-p target)
                    (insert-directory (file-name-as-directory target) switches nil t)
                    (dired-posframe--text-preview)))
                 ((and (file-regular-p target) (file-readable-p target))
                  (let ((attributes (file-attributes target)))
                    (when attributes
                      (dired-posframe--prepare-file
                       path target (file-attribute-size attributes))))))))))
      (file-error nil))))

(defun dired-posframe--render-preview (preview)
  "Render prepared PREVIEW in the current buffer."
  (let* ((inhibit-read-only t)
         (text (car preview))
         (mode (or (cdr preview) 'fundamental-mode))
         (enable-local-variables nil)
         (enable-local-eval nil))
    (widen)
    (unless (eq major-mode 'fundamental-mode)
      (fundamental-mode))
    (erase-buffer)
    (set-buffer-multibyte (not (eq mode 'image-mode)))
    (insert text)
    (goto-char (point-min))
    (condition-case nil
        (unless (set-auto-mode-0 mode (eq mode 'fundamental-mode))
          (fundamental-mode))
      (error
       (fundamental-mode)
       (when (eq mode 'image-mode)
         (erase-buffer)
         (set-buffer-multibyte t)
         (insert "Image preview unavailable.\n"))))
    (buffer-disable-undo)
    (set-buffer-modified-p nil)
    (setq buffer-read-only t)
    (goto-char (point-min))))

(defun dired-posframe--show ()
  "Show dired-posframe for the current Dired item."
  (when (eq (window-buffer) (current-buffer))
    (when (and dired-posframe--manual-source
               (not (eq dired-posframe--manual-source (current-buffer))))
      (dired-posframe--hide))
    (setq dired-posframe--recent-context (dired-posframe--context))
    (let* ((path (and (derived-mode-p 'dired-mode) (dired-get-filename nil t)))
           (switches (or (and (boundp 'dired-actual-switches) dired-actual-switches)
                         dired-listing-switches))
           (workable (posframe-workable-p))
           (preview (and path workable
                         (dired-posframe--prepare-preview path switches))))
      (when (and path (not workable))
        (warn "`posframe' can not be workable in your environment"))
      (if preview
          (progn
            (with-current-buffer (get-buffer-create dired-posframe-buffer)
              (let ((default-directory (file-name-directory path)))
                (dired-posframe--render-preview preview)))
            (dired-posframe--display dired-posframe-buffer))
        (dired-posframe--hide)
        nil))))

;;;###autoload
(defun dired-posframe-show ()
  "Show dired-posframe manually without enabling `dired-posframe-mode'.
To hide, invoke `keyboard-quit'."
  (interactive)
  (when (dired-posframe--show)
    (dired-posframe--clear-manual-source)
    (setq dired-posframe--manual-source (current-buffer))
    (add-hook 'kill-buffer-hook #'dired-posframe--hide-manual nil t)
    (add-hook 'change-major-mode-hook #'dired-posframe--hide-manual nil t)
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
  (when (and dired-posframe-mode
             (eq (current-buffer) (nth 1 dired-posframe--recent-context)))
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
