;;; func-lazy.el --- basic toolkit  -*- lexical-binding: t; -*-

;; Copyright (C) 2023  Haoran Liu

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
(defun my/upcase-word ()
  "Convert the entire word at point to uppercase."
  (interactive)
  (save-excursion
    (let ((bounds (bounds-of-thing-at-point 'symbol)))
      (when bounds
        (upcase-region (car bounds) (cdr bounds))))))

;;;###autoload
(defun my/downcase-word ()
  "Convert the entire word at point to lowercase."
  (interactive)
  (save-excursion
    (let ((bounds (bounds-of-thing-at-point 'symbol)))
      (when bounds
        (downcase-region (car bounds) (cdr bounds))))))

;;;###autoload
(defun my/merge-line-down ()
  "Merge the current line with the line below it."
  (interactive)
  (next-line)
  (delete-indentation))

;;;###autoload
(defun my/clear-current-line ()
  "Delete the current line without removing the final newline."
  (interactive)
  (delete-region (point-at-bol) (point-at-eol)))

;;;###autoload
(defun my/smart-kill-line ()
  "Kill to the end of the line and kill whole line on the next call.
1. xxx|xxx  kill-line
2. xxxxxx|  clear-current-line
3. |xxxxxx  clear-current-line
4. |        kill-line"
  (interactive)
  (let ((orig-point (point)))
    (move-end-of-line 1)
    (cond ((bolp) (kill-line))           ;; 空行
          ((= orig-point (point))        ;; 光标位于行尾
           (my/clear-current-line))
          ((= orig-point (point-at-bol)) ;; 光标位于行首
           (my/clear-current-line))
          (t (goto-char orig-point)      ;; 光标位于行中
             (kill-line)))))

;;;###autoload
(defun my/mark-whole-word ()
  "Mark the whole word at point without moving the cursor."
  (interactive)
  (let ((bounds (bounds-of-thing-at-point 'word)))
    (when bounds
      (push-mark (car bounds) t t)
      (goto-char (cdr bounds)))))

;;;###autoload
(defun my/create-scratch-buffer ()
  "Create a scratch buffer."
  (interactive)
  (switch-to-buffer (get-buffer-create "*scratch*"))
  (lisp-interaction-mode)
  (read-only-mode 0))

(provide 'func-lazy)
;;; func-lazy ends here
