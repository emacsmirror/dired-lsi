;;; dired-lsi.el --- Show directory descriptions in Dired  -*- lexical-binding: t; -*-

;; Copyright (C) 2020  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
;; Version: 1.0.1
;; Keywords: convenience
;; Package-Requires: ((emacs "26.1"))
;; URL: https://github.com/conao3/dired-lsi.el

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

;; Show directory descriptions in Dired.

;; To use this package, simply add this to your init.el:
;;   (add-hook 'dired-mode-hook 'dired-lsi-mode)

;; If you use `dired-git', I suggest below customize.
;;   (setq dired-lsi-create-spacer-fn
;;         (lambda () (when all-the-icons-dired-mode "  \t")))


;;; Code:

(require 'cl-lib)
(require 'dired)
(require 'subr-x)

(defgroup dired-lsi nil
  "Show directory descriptions in Dired."
  :group 'convenience
  :link '(url-link :tag "Github" "https://github.com/conao3/dired-lsi.el"))

(defcustom dired-lsi-separator " / "
  "Separator between item and description."
  :group 'dired-lsi
  :type 'string)

(define-obsolete-variable-alias 'dired-lsi--create-spacer-fn
  'dired-lsi-create-spacer-fn "1.0.2")

(defcustom dired-lsi-create-spacer-fn #'ignore
  "Function to return extra indentation for description continuations.
Call it with no arguments.  It should return a string or nil."
  :group 'dired-lsi
  :type 'function)

(defface dired-lsi-default-face
  '((t (:inherit font-lock-warning-face)))
  "Face for directory descriptions."
  :group 'dired-lsi)


;;; Functions

(defvar dired-lsi-mode)

(defvar-local dired-lsi--listing-tick nil
  "Character modification tick of the last refreshed listing.")

(defun dired-lsi--add-overlay (pos string)
  "Add overlay to display STRING at POS."
  (let ((ov (make-overlay (1- pos) pos)))
    (overlay-put ov 'dired-lsi-overlay t)
    (overlay-put ov 'evaporate t)
    (overlay-put ov 'after-string string)))

(defun dired-lsi--overlays-in (beg end)
  "Get all dired-lsi overlays between BEG and END."
  (cl-remove-if-not
   (lambda (ov)
     (overlay-get ov 'dired-lsi-overlay))
   (overlays-in beg end)))

(defun dired-lsi--remove-all-overlays ()
  "Remove all `dired-lsi' overlays."
  (save-restriction
    (widen)
    (mapc #'delete-overlay
          (dired-lsi--overlays-in (point-min) (point-max)))))

(defun dired-lsi--read-description (dir)
  "Read the description for DIR, returning nil if unavailable."
  (let ((file (expand-file-name ".description.lsi" dir)))
    (condition-case nil
        (when (and (file-regular-p file) (file-readable-p file))
          (with-temp-buffer
            (insert-file-contents file)
            (buffer-string)))
      (file-error nil))))

(defun dired-lsi--modify-description (desc)
  "Format DESC to display at point at the end of a Dired line."
  (when desc
    (setq desc (string-trim-right desc))
    (unless (string-empty-p desc)
      (when (string-match-p "\n" desc)
        (setq desc
              (replace-regexp-in-string
               "\n" (concat "\n" (funcall dired-lsi-create-spacer-fn)
                            (make-string (+ (current-column)
                                            (string-width dired-lsi-separator))
                                         ?\s))
               desc t t)))
      (concat dired-lsi-separator
              (propertize desc 'face 'dired-lsi-default-face)))))

(defun dired-lsi--refresh ()
  "Refresh directory descriptions in the current Dired buffer."
  (save-match-data
    (save-excursion
      (save-restriction
        (widen)
        (dired-lsi--remove-all-overlays)
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((item (dired-get-filename nil 'noerror))
                      (desc (dired-lsi--read-description item)))
            (end-of-line)
            (when-let* ((display (dired-lsi--modify-description desc)))
              (dired-lsi--add-overlay (point) display)))
          (forward-line 1))
        (setq dired-lsi--listing-tick (buffer-chars-modified-tick))))))

(defun dired-lsi--refresh-if-changed ()
  "Refresh descriptions after a command changes the listing."
  (unless (eql dired-lsi--listing-tick (buffer-chars-modified-tick))
    (dired-lsi--refresh)))


;;; Main

(defvar dired-lsi-description-history nil)

;;;###autoload
(defun dired-lsi-add-description (dir desc)
  "Set the description of directory DIR to DESC.
Remove the description file when DESC is empty."
  (interactive
   (let ((dir (dired-get-filename nil 'allow-dir)))
     (unless (file-directory-p dir)
       (user-error "Select a directory to describe"))
     (list dir (read-string "Description: "
                            (dired-lsi--read-description dir)
                            'dired-lsi-description-history))))
  (let ((file (expand-file-name ".description.lsi" dir)))
    (if (string-empty-p desc)
        (when (or (file-exists-p file) (file-symlink-p file))
          (delete-file file))
      (with-temp-file file
        (insert desc))))
  (when dired-lsi-mode
    (dired-lsi--refresh)))

;;;###autoload
(defun dired-lsi-mkdir-with-description (name desc)
  "Make directory named NAME with dired-lsi DESC."
  (interactive
   (list (read-string "Directory name: ")
         (read-string "Description: " nil 'dired-lsi-description-history)))
  (let ((dir (expand-file-name name)))
    (when (file-exists-p dir)
      (user-error "Directory entry already exists: %s" dir))
    (mkdir dir)
    (dired-lsi-add-description dir desc)
    (when (derived-mode-p 'dired-mode)
      (dired-revert))))


;;; Minor-mode

(defun dired-lsi--setup ()
  "Start displaying descriptions in the current buffer."
  (add-hook 'dired-after-readin-hook #'dired-lsi--refresh t t)
  (add-hook 'dired-hide-details-mode-hook #'dired-lsi--refresh t t)
  (add-hook 'post-command-hook #'dired-lsi--refresh-if-changed nil t)
  (add-hook 'change-major-mode-hook #'dired-lsi--teardown nil t)
  (dired-lsi--refresh))

(defun dired-lsi--teardown ()
  "Remove descriptions and refresh hooks from the current buffer."
  (remove-hook 'dired-after-readin-hook #'dired-lsi--refresh t)
  (remove-hook 'dired-hide-details-mode-hook #'dired-lsi--refresh t)
  (remove-hook 'post-command-hook #'dired-lsi--refresh-if-changed t)
  (remove-hook 'change-major-mode-hook #'dired-lsi--teardown t)
  (dired-lsi--remove-all-overlays)
  (kill-local-variable 'dired-lsi--listing-tick))

;;;###autoload
(define-minor-mode dired-lsi-mode
  "Display directory descriptions inline in Dired."
  :lighter " dired-lsi"
  (cond
   ((not dired-lsi-mode) (dired-lsi--teardown))
   ((derived-mode-p 'dired-mode) (dired-lsi--setup))
   (t (setq dired-lsi-mode nil))))

(provide 'dired-lsi)

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; dired-lsi.el ends here
