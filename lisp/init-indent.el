;;; init-indent.el --- indent config                 -*- lexical-binding: t; -*-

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
;; 只有 Go 语言使用 Tab 缩进，其他一律使用空格缩进，Vim 缩进应该向 Emacs 对齐
;; 在各个语言中设置？

;;; Code:
;; whitespace ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(require 'whitespace) ;; BUILT-IN 高亮行尾空白和制表符
(setq whitespace-style '(face trailing tabs tab-mark)
      ;; trailing 行尾空格
      ;; 给 tab 字符上色，使用 whitespace-tab 这个 face
      ;; tab-mark 把 tab 替换成 whitespace-display-mappings 里定义的可视字符
      whitespace-display-mappings '((tab-mark ?\t [?╌ ?╌ ?╌ ?>] [?- ?- ?- ?>]))) ;; ╌ ▸ →

(global-whitespace-mode 1) ;; 空白字符显示


;; indent ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(setq-default indent-tabs-mode nil) ;; 使用空格缩进，setq-default 对所有 buffer 生效，各 mode-hook 里再 setq-local 覆盖
(setq-default tab-width 4) ;; 制表符宽度为 4 个空格


;; text-mode，默认缩进函数 indent-relative 会尝试对齐上一非空行的下一个缩进点，一次 TAB 可能插入多个制表符
(define-key text-mode-map (kbd "TAB") #'tab-to-tab-stop) ;; 改为 tab-to-tab-stop 只前进到下一个制表位


;; 前端，统一用空格，每级缩进 2 列
(dolist (hook (list
               'web-mode-hook
               'js-mode-hook
               'typescript-mode-hook
               'css-mode-hook))
  (add-hook hook #'(lambda ()
                     (setq indent-tabs-mode nil)
                     (setq-local javascript-indent-level 2)           ;; 内置 js-mode 不读取这个变量
                     (setq-local js-indent-level 2)                   ;; js-mode 的缩进
                     (setq-local js2-basic-offset 2)                  ;; js2-mode 的基础缩进

                     (setq-local web-mode-attr-indent-offset 2)       ;; html 标签属性换行时的缩进
                     (setq-local web-mode-attr-value-indent-offset 2) ;; html 属性值换行时的缩进
                     (setq-local web-mode-code-indent-offset 2)       ;; 嵌入的 javascript、php 等代码的缩进
                     (setq-local web-mode-css-indent-offset 2)        ;; 嵌入的 css 缩进
                     (setq-local web-mode-markup-indent-offset 2)     ;; html 标签的嵌套缩进
                     (setq-local web-mode-sql-indent-offset 2)        ;; 字符串中的 sql 缩进

                     (setq-local css-indent-offset 2)                 ;; 独立 css 文件的缩进
                     (setq-local typescript-indent-level 2))))        ;; typescript-mode 的缩进

;; c 和 c++ 用空格，基础缩进为 4 列
(dolist (hook (list
               'c-mode-hook
               'c++-mode-hook))
  (add-hook hook #'(lambda ()
                     (setq-local indent-tabs-mode nil)
                     (setq-local c-basic-offset 4))))

;; yaml 缩进 2 列
(add-hook 'yaml-mode-hook #'(lambda () (setq-local yaml-indent-offset 2)))

;; python 缩进 4 列
(add-hook 'python-mode-hook #'(lambda () (setq-local python-indent-offset 4)))

;; shell 缩进 2 列
(add-hook 'sh-mode-hook #'(lambda () (setq-local sh-basic-offset 2
                                            sh-indentation 2)
                            ;; 参考 Google Shell Style Guide: https://google.github.io/styleguide/shellguide.html
                            ))

;; json-mode 沿用 js-mode 的缩进变量，每级 2 列
;; https://stackoverflow.com/a/24668842/14093697
(add-hook 'json-mode-hook #'(lambda () (setq-local js-indent-level 2)))

;; xml 子元素和换行的属性都缩进 2 列
(add-hook 'nxml-mode-hook #'(lambda () (setq nxml-child-indent 2 nxml-attribute-indent 2)))


(provide 'init-indent)
;;; init-indent.el ends here
