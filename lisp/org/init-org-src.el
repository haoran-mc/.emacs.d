;;; init-org-src.el --- org babel                    -*- lexical-binding: t; -*-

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
;; 保留 sql 和 diff 的语法高亮，关闭 org 源码编辑缓冲区的自动缩进
(defun my/org-src-disable-indentation ()
  "Disable automatic indentation when editing an Org SQL or diff block."
  (when (and org-src-mode (derived-mode-p 'sql-mode 'diff-mode 'yaml-mode))
    (setq-local indent-line-function #'ignore)))

(add-hook 'org-src-mode-hook #'my/org-src-disable-indentation)


(setq org-src-fontify-natively t         ;; 按源码语言高亮代码块
      org-src-tab-acts-natively t        ;; 在源码块内按 TAB 时使用对应语言的缩进
      org-src-preserve-indentation nil   ;; 允许 Org 调整源码块的整体缩进
      org-edit-src-content-indentation 2 ;; 退出 C-c ' 编辑时，正文比 #+begin_src 缩进两格
      org-confirm-babel-evaluate t       ;; 执行代码块前确认
      org-src-window-setup 'current-window) ;; 在当前窗口编辑代码块

;; org-src-lang-modes
;; C,c                → c-mode
;; C++,cpp            → c++-mode
;; sh,bash,shell      → sh-mode
;; elisp,emacs-lisp   → emacs-lisp-mode
;; python             → python-mode
;; sql                → sql-mode
;; diff               → diff-mode
;; plantuml           → plantuml-mode（由 init-plantuml.el 加载）


(org-babel-do-load-languages 'org-babel-load-languages ;; 哪些代码块可以在 org 中运行
                             '((emacs-lisp . t)
                               (plantuml   . t)))

(define-key org-src-mode-map (kbd "C-c C-c") 'org-edit-src-exit)

;; (add-hook org-babel-after-execute-hook 'org-redisplay-inline-images)


(provide 'init-org-src)
;;; init-org-src.el ends here
