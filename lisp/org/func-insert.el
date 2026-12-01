;;; func-insert.el ---quickly insert in org           -*- lexical-binding: t; -*-

;; Copyright (C) 2024  Haoran Liu

;; Author: Haoran Liu <haoran.mc@outlook.com>
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:


;;;###autoload
(defun my/org-insert-stamp-inactive ()
  "insert an inactive stamp time."
  (interactive)
  (org-time-stamp-inactive '(16)))

;;;###autoload
(defun my/org-insert-image ()
  "Save a PNG from the clipboard using a filename I enter."
  (interactive)
  (let ((name (string-trim (read-string "Enter file name: "))))
    (when (or (member name '("" "." ".."))
              (string-match-p "[/\n\r]" name))
      (user-error "请输入不带路径的图片文件名"))
    (unless (string-suffix-p ".png" name t)
      (setq name (concat name ".png")))
    (let ((image-file (expand-file-name (concat "images/" name))))
      (when (or (file-exists-p image-file) (file-symlink-p image-file))
        (user-error "图片已存在 %s" image-file))
      (my/org-insert-clipboard-png image-file))))

;;;###autoload
(defun my/org-insert-image-with-timestamp ()
  "Save a PNG from the clipboard using a timestamp as its filename."
  (interactive)
  ;; 用 Unix 时间戳（秒）作为图片文件名。
  (my/org-insert-clipboard-png (expand-file-name (format-time-string "images/%s.png"))))

(defun my/org-insert-clipboard-png (image-file)
  "Save a clipboard PNG to IMAGE-FILE and insert its Org link."
  (make-directory (file-name-directory image-file) t)
  (do-applescript
   (concat "set png_data to the clipboard as «class PNGf»\n"
           "set f to open for access (POSIX file " (prin1-to-string image-file)
           ") with write permission\n"
           "write png_data to f\nclose access f"))
  ;; 链接路径的格式交给 Org 决定。
  (org-insert-link nil (concat "file:" image-file) "")
  (message "%s" image-file))

;;;###autoload
(defun my/dwim-create-link-with-datetime ()
  "Create a link with current datetime and filename from the word at point.
The word at point is treated as a filename. Any consecutive hyphens or underscores
are treated as a single unit and preserved in the filename."
  (interactive)
  (let* ((bounds (bounds-of-thing-at-point 'symbol))
         (start (car bounds))
         (end (cdr bounds))
         (filename (buffer-substring-no-properties start end))
         (clean-filename (replace-regexp-in-string "\\([-_]+\\)" " " filename))
         (clean-filename (replace-regexp-in-string "^\\s-+\\|\\s-+$" "" clean-filename))
         (date (format-time-string "%y%m%d"))
         (link-filename (format "%s-%s.org" date filename))
         (link-description clean-filename))
    (delete-region start end)
    (org-insert-link nil (concat "./" link-filename) link-description)))


(provide 'func-insert)
;;; func-insert.el ends here
