;;; init-formatter.el --- define commands which run reformatters on the current Emacs buffer  -*- lexical-binding: t; -*-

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
(require 'reformatter)

(reformatter-define reformatter-gofmt
  :program "goimports") ;; 不要使用 gofmt，它不会 remove import
;; → then this code generate two commands: reformatter-gofmt-buffer、reformatter-gofmt-region
;;                 and a local minor mode: reformatter-gofmt-on-save-mode
;; (add-hook 'go-mode-hook 'evgeni-gofmt-on-save-mode)

;; https://github.com/scop/emacs-ruff-format/blob/main/ruff-format.el
(reformatter-define reformatter-pyfmt
  :program "ruff"
  :args (list "format" "--stdin-filename" (or (buffer-file-name) input-file))
  :lighter " RuffFmt")

(reformatter-define reformatter-rustfmt
  :program "rustfmt")

(reformatter-define reformatter-shfmt
  :program "shfmt" ;; go install mvdan.cc/sh/v3/cmd/shfmt@latest
  :args (list "-i" "2" "--filename" (or (buffer-file-name) input-file))
  :lighter " ShFmt")

(reformatter-define reformatter-tomlfmt
  :program "taplo" ;; brew install taplo
  :args (list "fmt" "-"))

(reformatter-define reformatter-prettier
  :program "prettier" ;; npm install -g prettier
  :args (list "--stdin-filepath"
              (or buffer-file-name (user-error "Buffer 未关联文件，无法使用 Prettier"))))

(reformatter-define reformatter-clang-format
  :program "clang-format" ;; brew install clang-format
  :args (let ((file (or buffer-file-name (user-error "Buffer 未关联文件，无法使用 clang-format"))))
          (list "--assume-filename" file
                "--style" (if (or (locate-dominating-file file ".clang-format")
                                  (locate-dominating-file file "_clang-format"))
                              "file" ;; 优先使用项目配置
                            (concat "file:" (expand-file-name "~/dotfiles/.clang-format"))))))

(defun my/format-code-dwim ()
  "Format the current buffer based on its major mode."
  (interactive)
  (cond
   ;;================= frontend
   ((or (memq major-mode '( js-mode js-jsx-mode typescript-mode css-mode html-mode mhtml-mode vue-mode
                            markdown-mode gfm-mode yaml-mode))
        (and (eq major-mode 'web-mode) buffer-file-name
             (member (file-name-extension buffer-file-name) '("html" "htm" "vue" "jsx"))))
    (reformatter-prettier-buffer))

   ((eq major-mode 'web-mode)
    (web-mode-buffer-indent)) ;; JSP、WXML 等模板只做缩进

   ;;=================
   ((eq major-mode 'org-mode)
    (let ((org-src-tab-acts-natively nil)) ;; 格式化正文时跳过源码块内部缩进
      (my/indent-buffer)))

   ((memq major-mode '(emacs-lisp-mode nxml-mode))
    (my/indent-buffer))

   ;; c/c++
   ((memq major-mode '(c++-mode c-mode))
    (reformatter-clang-format-buffer))

   ((eq major-mode 'json-mode)
    (json-mode-beautify (point-min) (point-max)))

   ((eq major-mode 'go-mode)
    (reformatter-gofmt-buffer))

   ((eq major-mode 'python-mode)
    (reformatter-pyfmt-buffer))

   ((eq major-mode 'rust-mode)
    (reformatter-rustfmt-buffer))

   ((eq major-mode 'sh-mode)
    (reformatter-shfmt-buffer))

   ((eq major-mode 'toml-mode)
    (reformatter-tomlfmt-buffer))

   ;; 没有专用格式化工具，尝试使用 Eglot
   ((and (featurep 'eglot) (eglot-managed-p)
         (eglot-server-capable :documentFormattingProvider))
    (eglot-format-buffer))

   (t
    (message "Unsupported major mode: %s" major-mode))))


(provide 'init-formatter)
;;; init-formatter.el ends here
