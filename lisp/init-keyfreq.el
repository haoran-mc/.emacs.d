;;; init-keyfreq.el ---how many times you used a command  -*- lexical-binding: t; -*-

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

;; https://blog.binchen.org/posts/how-to-be-extremely-efficient-in-emacs.html

;;; Code:
(require 'keyfreq) ;; 跟踪 emacs 命令使用频率


;; https://github.com/redguardtoo/emacs.d/blob/master/lisp/init-keyfreq.el
(defun turnon-keyfreq-mode ()
  "Turn on keyfreq."
  (interactive)
  ;; Fire up keyfreq a few seconds later to start up emacs faster
  (my-run-with-idle-timer 4 (lambda ()
                              (keyfreq-mode 1)
                              (keyfreq-autosave-mode 1))))


(with-eval-after-load 'keyfreq
  (setq keyfreq-excluded-commands
        '(self-insert-command      ;; 普通字符输入
          org-self-insert-command  ;; org 模式下的字符输入
          mac-mwheel-scroll        ;; macOS 滚轮和触控板滚动
          evil-backward-char       ;; h 左移
          evil-next-line           ;; j 下移
          evil-previous-line       ;; k 上移
          evil-forward-char        ;; l 右移
          undefined))              ;; 未定义的按键
  (setq keyfreq-excluded-regexp
        '("^acm-")))               ;; 排除所有以 acm- 开头的补全命令


(keyfreq-mode 1)
(keyfreq-autosave-mode 1)


(provide 'init-keyfreq)
;;; init-keyfreq.el ends here
