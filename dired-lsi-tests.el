;;; dired-lsi-tests.el --- Test definitions for dired-lsi  -*- lexical-binding: t; -*-

;; Copyright (C) 2019  Naoya Yamashita

;; Author: Naoya Yamashita <conao3@gmail.com>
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

;; Test definitions for `dired-lsi'.


;;; Code:

(require 'cort)
(require 'dired-lsi)
(require 'dired-aux)

(defmacro dired-lsi-tests--with-listing (dir &rest body)
  "Create a Dired listing of temporary directory DIR and run BODY."
  (declare (indent 1))
  `(let* ((,dir (file-name-as-directory (make-temp-file "dired-lsi-" t)))
          (dired-listing-switches "-al")
          (buffer (dired-noselect ,dir)))
     (unwind-protect
         (with-current-buffer buffer ,@body)
       (kill-buffer buffer)
       (delete-directory ,dir t))))

(defun dired-lsi-tests--descriptions ()
  "Return rendered descriptions in listing order."
  (mapcar (lambda (overlay)
            (substring-no-properties (overlay-get overlay 'after-string)))
          (sort (dired-lsi--overlays-in (point-min) (point-max))
                (lambda (left right)
                  (< (overlay-start left) (overlay-start right))))))

(cort-deftest dired-lsi-mode-restores-dired
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "docs" "Read me")
       (let ((listing (buffer-string))
             (invisibility (copy-tree buffer-invisibility-spec))
             (width tab-width)
             (local-width (local-variable-p 'tab-width))
             (other-overlay (make-overlay (point-min) (1+ (point-min)))))
         (dired-lsi-mode 1)
         (dired-lsi-mode 1)
         (dired-goto-file (expand-file-name "docs" dir))
         (let ((descriptions (dired-lsi-tests--descriptions))
               (position (point)))
           (dired-lsi--refresh-if-changed)
           (narrow-to-region (line-beginning-position) (line-end-position))
           (dired-lsi-mode -1)
           (widen)
           (list descriptions
                 (= position (point))
                 (equal-including-properties listing (buffer-string))
                 (equal invisibility buffer-invisibility-spec)
                 (= width tab-width)
                 (eq local-width (local-variable-p 'tab-width))
                 (null (dired-lsi-tests--descriptions))
                 (eq (overlay-buffer other-overlay) (current-buffer))))))
     '((" / Read me") t t t t t t t))))

(cort-deftest dired-lsi-mode-refreshes-each-buffer
  '((:equal
     (dired-lsi-tests--with-listing first
       (dired-lsi-mode 1)
       (dired-lsi-tests--with-listing second
         (dired-lsi-mkdir-with-description "docs" "Old")
         (dired-lsi-mode 1)
         (with-current-buffer (dired-noselect first)
           (dired-lsi-mode -1))
         (with-temp-file (expand-file-name "docs/.description.lsi" second)
           (insert "New"))
         (dired-revert)
         (let ((updated (dired-lsi-tests--descriptions)))
           (delete-file (expand-file-name "docs/.description.lsi" second))
           (dired-revert)
           (list updated (dired-lsi-tests--descriptions)))))
     '((" / New") nil))))

(cort-deftest dired-lsi-mode-ignores-invalid-description-files
  '((:equal
     (dired-lsi-tests--with-listing dir
       (mkdir (expand-file-name "bad/.description.lsi" dir) t)
       (write-region "" nil (expand-file-name "plain-file" dir) nil 'silent)
       (dired-lsi-mkdir-with-description "empty" "")
       (dired-lsi-mkdir-with-description "spaces" "   \n")
       (dired-lsi-mkdir-with-description "valid" "Visible")
       (dired-lsi-mode 1)
       (dired-lsi-tests--descriptions))
     '(" / Visible"))))

(cort-deftest dired-lsi-mode-updates-after-listing-edits
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "first" "First")
       (dired-lsi-mode 1)
       (dired-lsi--refresh-if-changed)
       (let ((overlay (car (dired-lsi--overlays-in (point-min) (point-max)))))
         (dired-next-line 1)
         (dired-lsi--refresh-if-changed)
         (let ((same-overlay (eq overlay (car (dired-lsi--overlays-in
                                               (point-min) (point-max))))))
           (mkdir (expand-file-name "second" dir))
           (with-temp-file (expand-file-name "second/.description.lsi" dir)
             (insert "Second"))
           (dired-add-entry (expand-file-name "second" dir))
           (dired-lsi--refresh-if-changed)
           (let ((both (dired-lsi-tests--descriptions)))
             (dired-goto-file (expand-file-name "first" dir))
             (dired-do-kill-lines 1)
             (dired-lsi--refresh-if-changed)
             (list same-overlay (length both)
                   (dired-lsi-tests--descriptions))))))
     '(t 2 (" / Second")))))

(cort-deftest dired-lsi-mode-aligns-literal-multiline-descriptions
  '((:equal
     (dired-lsi-tests--with-listing dir
       (dired-lsi-mkdir-with-description "docs" "First\nSecond\n")
       (let ((dired-lsi-separator " 界 ")
             (dired-lsi-create-spacer-fn (lambda () "\\&")))
         (dired-lsi-mode 1)
         (dired-hide-details-mode 1)
         (dired-goto-file (expand-file-name "docs" dir))
         (let ((indent (make-string (+ (save-excursion
                                         (end-of-line)
                                         (current-column))
                                       (string-width dired-lsi-separator))
                                    ?\s)))
           (equal (dired-lsi-tests--descriptions)
                  (list (concat " 界 First\n\\&" indent "Second"))))))
     t)))

(cort-deftest dired-lsi-mode-runs-from-dired-mode-hook
  '((:equal
     (let ((dired-mode-hook (list #'dired-lsi-mode)))
       (dired-lsi-tests--with-listing dir
         (dired-lsi-mkdir-with-description "docs" "Automatic")
         (list dired-lsi-mode (dired-lsi-tests--descriptions))))
     '(t (" / Automatic")))))

;; Local Variables:
;; indent-tabs-mode: nil
;; End:

;;; dired-lsi-tests.el ends here
